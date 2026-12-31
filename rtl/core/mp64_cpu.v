// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_cpu.v — Megapad-64 CPU Core (major / full-featured)
// ============================================================================
//
// 64-bit CPU with RCA 1802-inspired register architecture and extended ISA.
//
// Key features:
//   - 32 × 64-bit GPRs, selectable PC (PSEL), data pointer (XSEL), SP (SPSEL)
//   - Variable-length instructions (1–11 bytes)
//   - 8-bit flags: [S I G P V N C Z]
//   - 8-bit D accumulator, Q flip-flop, T register (1802 heritage)
//   - 16 MEMALU ops on D via M(R(X))
//   - Hardware MUL (via mp64_mul wrapper, 4-cycle), iterative DIV (64-cycle)
//   - Vectored interrupts (IVT in memory), privilege levels, MPU
//   - I-cache interface with a 16-byte instruction buffer
//   - Tile/MEX engine dispatch
//   - Performance counters, BIST, DMA ring CSRs
//
// Execution structure: in-order buffered multi-state core
//   FETCH: requests complete instruction bytes through the I-cache interface
//   DECODE/execute: retires the buffered instruction or enters a longer path
// The named responsibilities are not a sustained one-instruction/clock pipe.
//
// Coding rules:
//   - Verilog-2001, synchronous reset (active-high), non-blocking assigns
//   - No vendor primitives, no `%` / `/` in synthesisable paths
//     (MUL uses `*` for structural inference; DIV uses iterative or trap)
//   - Portable across Kintex-7, Artix-7, ECP5, simulation
//

`include "mp64_pkg.vh"

module mp64_cpu #(
    parameter CORE_ID_W = MP64_CORE_ID_BITS
) (
    input  wire        clk,
    input  wire        rst,

    // === Core identification ===
    input  wire [CORE_ID_W-1:0] core_id,

    // === I-cache fetch interface ===
    output reg  [63:0] icache_addr,
    output reg         icache_req,
    input  wire [63:0] icache_data,
    input  wire        icache_hit,
    input  wire        icache_stall,
    input  wire        icache_error,
    input  wire [63:0] icache_error_addr,
    output reg         icache_enabled,
    output reg         icache_inv_all,
    output reg         icache_inv_line,
    output reg  [63:0] icache_inv_addr,
    output reg  [6:0]  icache_inv_size,

    // === Data bus master ===
    output reg         bus_valid,
    output reg  [63:0] bus_addr,
    output reg  [63:0] bus_wdata,
    output reg         bus_wen,
    output reg  [1:0]  bus_size,
    output reg         bus_port_io,  // asserted during OUT/INP memory cycles
    input  wire [63:0] bus_rdata,
    input  wire        bus_ready,
    input  wire        bus_error,

    // === Tile/MEX engine interface ===
    output reg         csr_wen,
    output reg  [7:0]  csr_addr,
    output reg  [63:0] csr_wdata,
    input  wire [63:0] csr_rdata,

    // The private tile engine owns the architectural legacy ACC lanes.
    // CPU-side SHA mutations return through a masked writeback channel.
    input  wire [255:0] legacy_acc_state,
    output reg  [3:0]   legacy_acc_wen,
    output reg  [255:0] legacy_acc_wdata,

    output reg         mex_valid,
    output reg  [1:0]  mex_ss,
    output reg  [1:0]  mex_op,
    output reg  [2:0]  mex_funct,
    output reg  [7:0]  mex_funct_byte,
    output reg  [63:0] mex_gpr_val,
    output reg  [7:0]  mex_imm8,
    output reg  [3:0]  mex_ext_mod,
    output reg         mex_ext_active,
    input  wire        mex_done,
    input  wire        mex_zero_valid,  // completion updates FLAGS.Z
    input  wire        mex_zero,
    input  wire        mex_busy,
    input  wire [2:0]  mex_fault,
    input  wire [63:0] mex_fault_addr,
    input  wire        mex_stall_cycle,
    // Successful 64-bit external-PHY word attributed to this core's private
    // tile engine. The pulse may precede the 512-bit tile terminal response.
    input  wire        perf_extmem_word,

    // Caller context sampled with every tile request.
    output wire [TACC_CALLER_BITS-1:0] tile_caller_id,
    output wire        tile_priv,
    output wire [63:0] tile_mpu_base,
    output wire [63:0] tile_mpu_limit,
    output wire        tile_mpu_enabled,
    output wire        tile_allow_cluster_spad,

    // TACC status/control use an acknowledged path independent of MEX.
    input  wire [63:0] tacc_status,
    output reg         tacc_ctl_valid,
    output reg  [63:0] tacc_ctl_wdata,
    input  wire        tacc_ctl_done,
    input  wire [2:0]  tacc_ctl_fault,

    // === Interrupts ===
    input  wire        irq_timer,
    input  wire        irq_uart,
    input  wire        irq_nic,
    input  wire        irq_ipi,
    // Pending mask of the mailbox, indexed by ID: the value CSR MBOX reads.
    input  wire [63:0] ipi_pending,
    // RTC uptime in ms, compared with WAKE_MS while IDL waits
    input  wire [63:0] rtc_uptime_ms,

    // === I-cache statistics (from icache module) ===
    input  wire [63:0] icache_stat_hits,
    input  wire [63:0] icache_stat_misses,

    // === System configuration ===
    input  wire [63:0] mem_size_bytes,

    // === External flags (EF1-EF4) ===
    input  wire [3:0]  ef_flags
);

    `include "mp64_cpu_funcs.vh"

    // ====================================================================
    // Register file
    // ====================================================================
    reg [63:0] R [0:31];
    reg [4:0]  psel, xsel, spsel;     // PC / X / SP selectors (5-bit for 32 regs)
    reg [4:0]  dssel;                 // Data-stack register selector (5-bit, reset 14)
    reg [7:0]  flags;                 // [S I G P V N C Z]

    wire [63:0] PC = R[psel];
    wire [63:0] SP = R[spsel];
    wire [63:0] RX = R[xsel];
    wire [63:0] DS = R[dssel];

    // Hardware stack bounds (CSRs 0x27-0x2C)
    reg [63:0] ds_floor, ds_top;
    reg [63:0] rs_floor, rs_top;
    reg [4:0]  stk_status;            // [4]=ACTIVE, [3]=RS>TOP, [2]=RS<FLOOR, [1]=DS>TOP, [0]=DS<FLOOR
    reg [63:0] prev_ds, prev_rs;
    reg        ds_sel_reloaded, rs_sel_reloaded;

    // 1802 heritage
    reg [7:0]  D;                     // 8-bit accumulator
    reg        Q;                     // Q flip-flop
    reg [15:0] T;                     // saved X|P on MARK (widened for 5-bit selectors)

    // IVT / trap
    reg [63:0] ivt_base;
    reg [7:0]  ivec_id;
    reg [63:0] trap_addr;
    reg [63:0] wake_ms;        // CSR WAKE_MS: IDL ends at this uptime; 0 = none
    reg        idle_wait;      // CPU_HALT was entered by IDL, not HALT
    reg [63:0] trap_return_pc;

    // Privilege / MPU. General execution retains the historical inert field;
    // TACC force-release is the deliberately narrow enforced exception.
    reg        priv_level;            // 0=supervisor, 1=user
    reg [63:0] mpu_base, mpu_limit;

    assign tile_caller_id        = core_id;
    assign tile_priv             = priv_level;
    assign tile_mpu_base         = mpu_base;
    assign tile_mpu_limit        = mpu_limit;
    assign tile_allow_cluster_spad = 1'b0;

    // Performance counters
    reg [63:0] perf_cycles, perf_stalls, perf_tileops, perf_extmem;
    reg        perf_enable;

    // BIST
    reg [1:0]  bist_status;
    reg [63:0] bist_fail_addr, bist_fail_data;
    reg [1:0]  bist_pattern;
    reg [2:0]  bist_phase;
    reg [19:0] bist_addr_cnt;
    reg        bist_running;

    // Tile self-test
    reg [1:0]  tile_selftest;
    reg [7:0]  tile_st_detail;
    reg [5:0]  tile_st_cnt;

    // DMA ring
    reg [63:0] dma_ring_base, dma_ring_size, dma_head, dma_tail;
    reg [63:0] dma_status, dma_ctrl;

    // EXT prefix
    reg [3:0]  ext_mod;
    reg        ext_active;

    // ====================================================================
    // Instruction prefetch buffer
    // ====================================================================
    reg [7:0]  ibuf [0:15];
    reg [4:0]  ibuf_len;
    reg [3:0]  ibuf_need;
    reg [63:0] fetch_pc;
    reg        fetch_active;

    wire [3:0] fam = ibuf[0][7:4];
    wire [3:0] nib = ibuf[0][3:0];

    // REX extension bits: a REX prefix (F1-F5) gives register fields their
    // fifth bit; other modifiers give none (rex_bits, mp64_cpu_funcs.vh).
    wire [2:0] rex = rex_bits(ext_active, ext_mod);
    wire rex_s = rex[0];   // source high bit
    wire rex_d = rex[1];   // dest high bit
    wire rex_n = rex[2];   // nibble high bit

    wire [4:0] nib5 = {rex_n, nib};
    wire [4:0] dst5 = {rex_d, ibuf[1][7:4]};
    wire [4:0] src5 = {rex_s, ibuf[1][3:0]};

    // ====================================================================
    // CPU FSM — extra state for BIST
    // ====================================================================
    localparam CPU_BIST        = 5'd8;  // reuse FETCH_MORE slot (major only)
    localparam CPU_SKIP_PREFIX    = 5'd23;
    localparam CPU_SKIP_CRYPTO = 5'd24;
    localparam CPU_IO          = 5'd26; // single-arbitration snooped Port I/O

    reg [4:0] cpu_state;
    reg       skip_has_prefix;   // the skipped instruction has a prefix
    reg [3:0] skip_mod;          // ... and this is its modifier
    reg       skip_is_mex;       // lookahead is a MEX function byte
    reg       skip_is_fp;        // lookahead is an EXT.FP operation byte
    reg [3:0] skip_mex_len;      // skipped MEX length without a control byte

    function [7:0] mex_fault_vector;
        input [2:0] fault;
        begin
            case (fault)
                MEX_FAULT_ILLEGAL: mex_fault_vector = IRQX_ILLEGAL_OP;
                MEX_FAULT_ALIGN:   mex_fault_vector = IRQX_ALIGN;
                MEX_FAULT_BUS:     mex_fault_vector = IRQX_BUS;
                MEX_FAULT_PRIV:    mex_fault_vector = IRQX_PRIV;
                default:           mex_fault_vector = IRQX_ILLEGAL_OP;
            endcase
        end
    endfunction

    function [7:0] select_icache_byte;
        input [63:0] data;
        input [2:0]  offset;
        begin
            case (offset)
                3'd0: select_icache_byte = data[7:0];
                3'd1: select_icache_byte = data[15:8];
                3'd2: select_icache_byte = data[23:16];
                3'd3: select_icache_byte = data[31:24];
                3'd4: select_icache_byte = data[39:32];
                3'd5: select_icache_byte = data[47:40];
                3'd6: select_icache_byte = data[55:48];
                default: select_icache_byte = data[63:56];
            endcase
        end
    endfunction

    // ====================================================================
    // Stack bounds & interrupt pending
    // ====================================================================
    wire ds_under_floor = (DS < ds_floor);
    wire ds_over_top    = (DS > ds_top);
    wire rs_under_floor = (SP < rs_floor);
    wire rs_over_top    = (SP > rs_top);
    wire ds_oob         = ds_under_floor | ds_over_top;
    wire rs_oob         = rs_under_floor | rs_over_top;
    wire ds_changed     = (DS != prev_ds) && !ds_sel_reloaded;
    wire rs_changed     = (SP != prev_rs) && !rs_sel_reloaded;
    wire stk_active     = stk_status[4];
    // ACTIVE clears at the first instruction boundary where both pointers lie
    // inside their bounds, so a waiting interrupt can fire on that boundary.
    wire stk_active_eff = stk_active && (ds_oob || rs_oob);
    wire [3:0] stk_fault_cause = {
        rs_changed & rs_over_top,
        rs_changed & rs_under_floor,
        ds_changed & ds_over_top,
        ds_changed & ds_under_floor
    };
    wire stk_fault_pending = !stk_active && (stk_fault_cause != 4'd0);
    wire [63:0] rs_clamp_lo = (rs_floor >= 64'd8) ? (rs_floor - 64'd8) : 64'd0;
    wire [63:0] sp_clamped  = (SP > rs_top)      ? rs_top
                            : (SP < rs_clamp_lo) ? rs_clamp_lo
                            :                      SP;

    reg        irq_pending;
    reg [3:0]  irq_vector;

    always @(*) begin
        irq_pending = 1'b0;
        irq_vector  = 4'd0;
        if (flags[6] && !stk_active_eff) begin  // I flag, held while ACTIVE
            if      (irq_ipi)   begin irq_pending = 1'b1; irq_vector = IRQX_IPI;             end
            else if (irq_timer) begin irq_pending = 1'b1; irq_vector = {1'b0, IRQ_TIMER};    end
            else if (irq_uart)  begin irq_pending = 1'b1; irq_vector = IRQX_UART;            end
            else if (irq_nic)   begin irq_pending = 1'b1; irq_vector = IRQX_NIC;             end
        end
    end

    // IDL wake sources: any enabled request, ignoring the I flag, and the
    // WAKE_MS deadline (docs/isa-reference.md).
    wire irq_request = irq_ipi | irq_timer | irq_uart | irq_nic;
    wire wake_due = (wake_ms != 64'd0) && (rtc_uptime_ms >= wake_ms);

    // ====================================================================
    // ALU instance
    // ====================================================================
    reg  [3:0]  alu_op;
    reg  [63:0] alu_a, alu_b;
    wire [63:0] alu_result;
    wire [7:0]  alu_flags_out;

    mp64_alu u_alu (
        .op       (alu_op),
        .a        (alu_a),
        .b        (alu_b),
        .flags_in (flags),
        .result   (alu_result),
        .flags_out(alu_flags_out)
    );

    // ====================================================================
    // Bitfield ALU instance (Tier 2 enabled — major core)
    // ====================================================================
    reg  [2:0]  bf_op;
    reg  [63:0] bf_a, bf_b;
    reg  [5:0]  bf_imm;
    wire [63:0] bf_result;
    wire        bf_flag_z, bf_flag_n;
    reg         bf_active;  // set during DECODE, checked in EXECUTE

    mp64_bitfield #(.ENABLE_TIER2(1)) u_bitfield (
        .op     (bf_op),
        .a      (bf_a),
        .b      (bf_b),
        .imm    (bf_imm),
        .result (bf_result),
        .flag_z (bf_flag_z),
        .flag_n (bf_flag_n)
    );

    // ====================================================================
    // CRC ISA instance (per-core, combinational)
    // ====================================================================
    reg  [3:0]  crypto_unit_r, crypto_op_r;
    reg  [4:0]  crypto_rd_r, crypto_rs_r;
    reg  [7:0]  crypto_imm_r;
    reg         crypto_active;
    reg  [63:0] crc_acc;
    reg  [2:0]  crc_mode;

    wire [63:0] crc_acc_out, crc_result;
    wire [2:0]  crc_mode_out;
    wire        crc_acc_we, crc_mode_we, crc_rd_we;

    mp64_crc_isa u_crc_isa (
        .op          (crypto_op_r),
        .rs_val      (R[crypto_rs_r]),
        .imm8        (crypto_imm_r),
        .crc_acc_in  (crc_acc),
        .crc_mode_in (crc_mode),
        .crc_acc_out (crc_acc_out),
        .crc_mode_out(crc_mode_out),
        .result      (crc_result),
        .acc_we      (crc_acc_we),
        .mode_we     (crc_mode_we),
        .rd_we       (crc_rd_we)
    );

    // ====================================================================
    // SHA-2 ISA instance (per-core, 64-cycle sequential)
    // ====================================================================
    reg  [1:0]  sha_mode;        // 0=SHA-256 (only mode in RTL)
    reg         sha_din_round;   // this compression completes a SHA.DIN
    reg         sha_rd_pending;  // a SHA block read is on the bus
    reg  [63:0] sha_msglen_lo;   // total message length, bits (low 64)
    reg  [63:0] sha_msglen_hi;   // high 64

    // Local shadow of TSRC0 for SHA.ROUND bus reads
    reg  [63:0] sha_tsrc0;

    // SHA W buffer (loaded from tile memory before compression)
    reg  [31:0] sha_w_buf [0:15];
    reg  [3:0]  sha_load_cnt;   // 0..7 for 8 × 64-bit bus reads

    // Flatten SHA word arrays at the module boundary for synthesis tools that
    // do not support unpacked-array ports.
    wire [511:0] sha_w_flat;
    wire [255:0] sha_h_in_flat;
    wire [255:0] sha_h_out_flat;
    genvar sha_pack_i;
    generate
        for (sha_pack_i = 0; sha_pack_i < 16;
             sha_pack_i = sha_pack_i + 1) begin : g_sha_w_pack
            assign sha_w_flat[sha_pack_i*32 +: 32] =
                sha_w_buf[sha_pack_i];
        end
    endgenerate
    assign sha_h_in_flat[0*32 +: 32] = legacy_acc_state[0*64 + 32 +: 32]; // a
    assign sha_h_in_flat[1*32 +: 32] = legacy_acc_state[0*64 +  0 +: 32]; // b
    assign sha_h_in_flat[2*32 +: 32] = legacy_acc_state[1*64 + 32 +: 32]; // c
    assign sha_h_in_flat[3*32 +: 32] = legacy_acc_state[1*64 +  0 +: 32]; // d
    assign sha_h_in_flat[4*32 +: 32] = legacy_acc_state[2*64 + 32 +: 32]; // e
    assign sha_h_in_flat[5*32 +: 32] = legacy_acc_state[2*64 +  0 +: 32]; // f
    assign sha_h_in_flat[6*32 +: 32] = legacy_acc_state[3*64 + 32 +: 32]; // g
    assign sha_h_in_flat[7*32 +: 32] = legacy_acc_state[3*64 +  0 +: 32]; // h

    // SHA engine outputs
    wire        sha_h_we;
    wire        sha_busy;
    wire        sha_done;

    reg         sha_start_r;

    mp64_sha2_isa u_sha2_isa (
        .clk     (clk),
        .rst_n   (~rst),
        .start   (sha_start_r),
        .w_in    (sha_w_flat),
        .h_in    (sha_h_in_flat),
        .h_out   (sha_h_out_flat),
        .h_we    (sha_h_we),
        .busy    (sha_busy),
        .done    (sha_done)
    );

    // ====================================================================
    // Multi-cycle temporaries
    // ====================================================================
    reg [63:0] mem_data;
    reg [4:0]  dst_reg, src_reg;
    reg [63:0] effective_addr;
    reg [3:0]  mem_sub;
    reg [127:0] mul_result;
    reg        mul_start_r;
    reg        mul_is_signed_r;
    reg [63:0] mul_op_a, mul_op_b;

    // Iterative divider state
    reg        div_active;
    reg        div_signed_op;
    reg [63:0] div_dividend, div_divisor;
    reg [63:0] div_quotient, div_remainder;
    reg [6:0]  div_cycle;
    reg        div_done_r;
    reg [3:0]  div_op_nib;       // which MULDIV sub-op (4–7)

    // mp64_mul instance
    wire [127:0] mul_u_result;
    wire         mul_u_done;
    wire         mul_u_busy;

    // Scalar FP unit (EXT.FP, docs/floating-point.md §8-§10).  FPCSR keeps
    // RM in [2:0] and the sticky flags in [8:4]; bit 3 reads zero.
    reg  [8:0]  fpcsr;
    reg         fpu_start_r;
    reg  [7:0]  fpu_op_r;
    reg  [63:0] fpu_a_r, fpu_b_r, fpu_c_r;
    wire        fpu_busy;
    wire        fpu_done;
    wire        fpu_write;
    wire [63:0] fpu_result;
    wire [4:0]  fpu_flags;
    wire [3:0]  fpu_cmp;

    mp64_fpu u_fpu (
        .clk     (clk),
        .rst     (rst),
        .start   (fpu_start_r),
        .op      (fpu_op_r),
        .rd_val  (fpu_a_r),
        .rs_val  (fpu_b_r),
        .rt_val  (fpu_c_r),
        .rm_dyn  (fpcsr[2:0]),
        .busy    (fpu_busy),
        .done    (fpu_done),
        .result  (fpu_result),
        .write_rd(fpu_write),
        .flags   (fpu_flags),
        .cmp     (fpu_cmp)
    );

    mp64_mul #(.LATENCY(4)) u_mul (
        .clk       (clk),
        .rst       (rst),
        .start     (mul_start_r),
        .is_signed (mul_is_signed_r),
        .a         (mul_op_a),
        .b         (mul_op_b),
        .result    (mul_u_result),
        .done      (mul_u_done),
        .busy      (mul_u_busy)
    );
    reg [7:0]  memalu_byte;
    reg [3:0]  memalu_sub;
    reg [2:0]  io_port;
    reg        io_is_inp;
    reg        io_is_byte;
    reg [2:0]  post_action;

    // String engine state
    reg        string_start_r;
    reg [3:0]  string_op_r;
    reg [4:0]  string_dst_reg;
    reg [4:0]  string_src_reg;

    // String engine wires
    wire        str_done;
    wire [63:0] str_out_src, str_out_dst, str_out_len, str_out_result;
    wire        str_flag_z, str_flag_g;
    wire        str_bus_req, str_bus_wr;
    wire [63:0] str_bus_addr, str_bus_wdata;

    mp64_string u_string (
        .clk       (clk),
        .rst       (rst),
        .start     (string_start_r),
        .op        (string_op_r),
        .src_addr  (R[string_src_reg]),
        .dst_addr  (R[string_dst_reg]),
        .length    ((string_op_r == 4'h02) ? R[string_src_reg] : R[0]),
        .fill_byte (D),
        .done      (str_done),
        .out_src   (str_out_src),
        .out_dst   (str_out_dst),
        .out_len   (str_out_len),
        .out_result(str_out_result),
        .flag_z    (str_flag_z),
        .flag_g    (str_flag_g),
        .bus_req   (str_bus_req),
        .bus_wr    (str_bus_wr),
        .bus_addr  (str_bus_addr),
        .bus_wdata (str_bus_wdata),
        .bus_ack   (bus_ready),
        .bus_rdata (bus_rdata)
    );

    // Dict engine state
    reg        dict_start_r;
    reg [3:0]  dict_op_r;
    reg [4:0]  dict_dst_reg;
    reg [4:0]  dict_src_reg;

    // Dict engine wires
    wire        dict_done;
    wire [63:0] dict_xt_out;
    wire        dict_flag_z, dict_flag_v;
    wire        dict_bus_req, dict_bus_wr;
    wire [63:0] dict_bus_addr, dict_bus_wdata;

    mp64_dict u_dict (
        .clk        (clk),
        .rst        (rst),
        .start      (dict_start_r),
        .op         (dict_op_r),
        .name_addr  (R[dict_src_reg]),
        .xt_in      (R[dict_dst_reg]),
        .done       (dict_done),
        .xt_out     (dict_xt_out),
        .flag_z     (dict_flag_z),
        .flag_v     (dict_flag_v),
        .bus_req    (dict_bus_req),
        .bus_wr     (dict_bus_wr),
        .bus_addr   (dict_bus_addr),
        .bus_wdata  (dict_bus_wdata),
        .bus_ack    (bus_ready),
        .bus_rdata  (bus_rdata),
        // Broadcast — tie off for single-core; SoC wires in multi-core
        .bcast_valid(),
        .bcast_hash (),
        .bcast_name_len(),
        .bcast_name (),
        .bcast_xt   (),
        .bcast_ack  (1'b1),
        .snoop_valid(1'b0),
        .snoop_hash (32'd0),
        .snoop_name_len(5'd0),
        .snoop_name (248'd0),
        .snoop_xt   (64'd0),
        .snoop_ack  ()
    );

    // MPU check (combinational)
    wire mpu_enabled = priv_level && (mpu_limit > mpu_base);
    wire addr_is_hbw = (effective_addr[63:32] == 32'd0)
                     && (effective_addr[31:20] >= 12'hFFD);
    wire addr_is_mmio = (effective_addr[63:32] == MP64_MMIO_HI);
    wire mpu_fault = priv_level && !addr_is_mmio && (
        addr_is_hbw ||
        (mpu_enabled && (effective_addr < mpu_base || effective_addr >= mpu_limit))
    );
    assign tile_mpu_enabled = mpu_enabled;

    // ====================================================================
    // Main FSM
    // ====================================================================
    always @(posedge clk) begin
        if (rst) begin
            cpu_state      <= CPU_FETCH;
            bus_valid      <= 1'b0;
            csr_wen        <= 1'b0;
            legacy_acc_wen <= 4'b0000;
            legacy_acc_wdata <= 256'd0;
            mex_valid      <= 1'b0;
            mex_funct_byte <= 8'd0;
            tacc_ctl_valid <= 1'b0;
            tacc_ctl_wdata <= 64'd0;
            ext_active     <= 1'b0;
            ext_mod        <= 4'd0;
            fetch_active   <= 1'b1;
            fetch_pc       <= 64'd0;
            ibuf_len       <= 5'd0;
            ibuf_need      <= 4'd1;
            skip_has_prefix <= 1'b0;
            skip_mod       <= 4'd0;
            skip_is_mex    <= 1'b0;
            skip_is_fp     <= 1'b0;
            skip_mex_len   <= 4'd0;
            fpcsr          <= 9'd0;
            fpu_start_r    <= 1'b0;

            icache_enabled <= 1'b1;
            icache_inv_all <= 1'b0;
            icache_inv_line<= 1'b0;
            icache_inv_addr<= 64'd0;
            icache_inv_size<= 7'd1;
            icache_req     <= 1'b0;

            psel   <= 5'd3;
            xsel   <= 5'd2;
            spsel  <= 5'd15;
            dssel  <= 5'd14;
            flags  <= 8'h40;          // I=1

            ds_floor        <= 64'd0;
            ds_top          <= 64'hFFFF_FFFF_FFFF_FFFF;
            rs_floor        <= 64'd0;
            rs_top          <= 64'hFFFF_FFFF_FFFF_FFFF;
            stk_status      <= 5'd0;
            prev_ds         <= 64'd0;
            prev_rs         <= 64'd0;
            ds_sel_reloaded <= 1'b0;
            rs_sel_reloaded <= 1'b0;

            ivt_base   <= 64'd0;
            ivec_id    <= 8'd0;
            trap_addr  <= 64'd0;
            wake_ms    <= 64'd0;
            idle_wait  <= 1'b0;
            trap_return_pc <= 64'd0;
            priv_level <= 1'b0;
            mpu_base   <= 64'd0;
            mpu_limit  <= 64'd0;
            D          <= 8'd0;
            Q          <= 1'b0;
            T          <= 16'd0;

            post_action <= POST_NONE;
            mem_sub     <= 4'd0;
            memalu_sub  <= 4'd0;
            memalu_byte <= 8'd0;
            io_port     <= 3'd0;
            io_is_inp   <= 1'b0;
            io_is_byte  <= 1'b0;
            bus_port_io <= 1'b0;

            string_start_r <= 1'b0;
            string_op_r    <= 4'd0;
            string_dst_reg <= 5'd0;
            string_src_reg <= 5'd0;

            dict_start_r   <= 1'b0;
            dict_op_r      <= 4'd0;
            dict_dst_reg   <= 5'd0;
            dict_src_reg   <= 5'd0;

            alu_op <= 4'd0;
            alu_a  <= 64'd0;
            alu_b  <= 64'd0;

            bf_op     <= 3'd0;
            bf_a      <= 64'd0;
            bf_b      <= 64'd0;
            bf_imm    <= 6'd0;
            bf_active <= 1'b0;

            crypto_unit_r  <= 4'd0;
            crypto_op_r    <= 4'd0;
            crypto_rd_r    <= 5'd0;
            crypto_rs_r    <= 5'd0;
            crypto_imm_r   <= 8'd0;
            crypto_active  <= 1'b0;
            crc_acc        <= 64'hFFFF_FFFF;
            crc_mode       <= 3'd0;

            sha_mode       <= 2'd0;
            sha_msglen_lo  <= 64'd0;
            sha_msglen_hi  <= 64'd0;
            sha_tsrc0      <= 64'd0;
            sha_load_cnt   <= 4'd0;
            sha_start_r    <= 1'b0;
            sha_din_round  <= 1'b0;
            sha_rd_pending <= 1'b0;

            mul_result <= 128'd0;
            mul_start_r     <= 1'b0;
            mul_is_signed_r <= 1'b0;
            mul_op_a        <= 64'd0;
            mul_op_b        <= 64'd0;
            div_active   <= 1'b0;
            div_signed_op<= 1'b0;
            div_dividend <= 64'd0;
            div_divisor  <= 64'd0;
            div_quotient <= 64'd0;
            div_remainder<= 64'd0;
            div_cycle    <= 7'd0;
            div_done_r   <= 1'b0;
            div_op_nib   <= 4'd0;

            perf_cycles  <= 64'd0;
            perf_stalls  <= 64'd0;
            perf_tileops <= 64'd0;
            perf_extmem  <= 64'd0;
            perf_enable  <= 1'b1;

            bist_status    <= 2'd0;
            bist_fail_addr <= 64'd0;
            bist_fail_data <= 64'd0;
            bist_pattern   <= 2'd0;
            bist_phase     <= 3'd0;
            bist_addr_cnt  <= 20'd0;
            bist_running   <= 1'b0;

            tile_selftest  <= 2'd0;
            tile_st_detail <= 8'd0;
            tile_st_cnt    <= 6'd0;

            dma_ring_base  <= 64'd0;
            dma_ring_size  <= 64'd0;
            dma_head       <= 64'd0;
            dma_tail       <= 64'd0;
            dma_status     <= 64'd0;
            dma_ctrl       <= 64'd0;

            R[0]  <= 64'd0; R[1]  <= 64'd0; R[2]  <= 64'd0; R[3]  <= 64'd0;
            R[4]  <= 64'd0; R[5]  <= 64'd0; R[6]  <= 64'd0; R[7]  <= 64'd0;
            R[8]  <= 64'd0; R[9]  <= 64'd0; R[10] <= 64'd0; R[11] <= 64'd0;
            R[12] <= 64'd0; R[13] <= 64'd0; R[14] <= 64'd0; R[15] <= 64'd0;
            R[16] <= 64'd0; R[17] <= 64'd0; R[18] <= 64'd0; R[19] <= 64'd0;
            R[20] <= 64'd0; R[21] <= 64'd0; R[22] <= 64'd0; R[23] <= 64'd0;
            R[24] <= 64'd0; R[25] <= 64'd0; R[26] <= 64'd0; R[27] <= 64'd0;
            R[28] <= 64'd0; R[29] <= 64'd0; R[30] <= 64'd0; R[31] <= 64'd0;

        end else begin
            bus_valid      <= 1'b0;
            bus_port_io    <= 1'b0;
            csr_wen        <= 1'b0;
            legacy_acc_wen <= 4'b0000;
            mex_valid      <= 1'b0;
            icache_inv_all <= 1'b0;
            icache_inv_line<= 1'b0;
            sha_start_r    <= 1'b0;

            // Performance counters
            if (perf_enable) begin
                perf_cycles <= perf_cycles + 64'd1;
                if ((cpu_state == CPU_FETCH   && icache_stall) ||
                    (cpu_state == CPU_MEM_READ  && !bus_ready) ||
                    (cpu_state == CPU_MEM_WRITE && !bus_ready) ||
                    (cpu_state == CPU_MEM_READ2 && !bus_ready) ||
                    (cpu_state == CPU_MEMALU_RD && !bus_ready) ||
                    (cpu_state == CPU_IO        && !bus_ready) ||
                    (cpu_state == CPU_IRQ_PUSH  && !bus_ready) ||
                    (cpu_state == CPU_IRQ_LOAD  && !bus_ready) ||
                    (cpu_state == CPU_SHA_LOAD  && !bus_ready) ||
                    (cpu_state == CPU_SHA_WAIT  && !sha_done) ||
                    (cpu_state == CPU_MEX_WAIT  && mex_stall_cycle) ||
                    (cpu_state == CPU_CSR_WAIT  && !tacc_ctl_done))
                    perf_stalls <= perf_stalls + 64'd1;
                if (cpu_state == CPU_MEX_WAIT && mex_done &&
                    mex_fault == MEX_FAULT_NONE)
                    perf_tileops <= perf_tileops + 64'd1;
                if (perf_extmem_word)
                    perf_extmem <= perf_extmem + 64'd1;
            end

            // Tile self-test countdown
            if (tile_selftest == 2'd1 && tile_st_cnt != 6'd0) begin
                tile_st_cnt <= tile_st_cnt - 6'd1;
                if (tile_st_cnt == 6'd1)
                    tile_selftest <= 2'd2;
            end

            // Instruction refills share the physical bus port with CPU data,
            // but the response owner is captured by mp64_core_bus_mux.  Only
            // an owner-qualified cache error reaches this path; errors from
            // a canceled refill are drained by the cache and ignored in
            // other states.  A fetch fault retires none of the instruction:
            // the saved PC is its first byte and the modifier is cleared
            // (docs/isa-reference.md, Trap Entry Sequence).  R[PSEL] is
            // that byte, except that a modifier prefix retired on its own
            // one byte before its body's fetch, and a SKIP's lookahead runs
            // after the two-byte SKIP advanced R[PSEL].
            if (icache_error &&
                    (cpu_state == CPU_FETCH || cpu_state == CPU_SKIP ||
                     cpu_state == CPU_SKIP_PREFIX ||
                     cpu_state == CPU_SKIP_CRYPTO)) begin
                trap_addr <= icache_error_addr;
                R[spsel] <= R[spsel] - 64'd8;
                effective_addr <= R[spsel] - 64'd8;
                if (cpu_state != CPU_FETCH)
                    trap_return_pc <= R[psel] - 64'd2;
                else if (ext_active)
                    trap_return_pc <= R[psel] - 64'd1;
                else
                    trap_return_pc <= R[psel];
                ext_active <= 1'b0;
                mem_data <= {55'd0, priv_level, flags};
                flags[6] <= 1'b0;
                priv_level <= 1'b0;
                ivec_id <= IRQX_BUS;
                post_action <= POST_IRQ_VEC;
                bus_size <= BUS_DWORD;
                icache_req <= 1'b0;
                ibuf_len <= 5'd0;
                ibuf_need <= 4'd1;
                cpu_state <= CPU_MEM_WRITE;
            end else if (bus_ready && bus_error &&
                    (cpu_state == CPU_MEMALU_RD ||
                     cpu_state == CPU_IO ||
                     cpu_state == CPU_SHA_LOAD ||
                     cpu_state == CPU_BIST ||
                     cpu_state == CPU_STRING ||
                     cpu_state == CPU_DICT)) begin
                // These multi-cycle engines also originate transactions on
                // the CPU data port.  Skip their normal completion block on
                // an errored response so neither sentinel data nor a false
                // successful beat can retire architecturally.  A SHA block
                // load ends its crypto operation here.
                bus_valid <= 1'b0;
                crypto_active <= 1'b0;
                sha_din_round <= 1'b0;
                sha_rd_pending <= 1'b0;
                trap_addr <= bus_addr;
                R[spsel] <= R[spsel] - 64'd8;
                effective_addr <= R[spsel] - 64'd8;
                trap_return_pc <= R[psel];
                mem_data <= {55'd0, priv_level, flags};
                flags[6] <= 1'b0;
                priv_level <= 1'b0;
                ivec_id <= IRQX_BUS;
                post_action <= POST_IRQ_VEC;
                bus_size <= BUS_DWORD;
                bist_running <= 1'b0;
                cpu_state <= CPU_MEM_WRITE;
            end else begin
            case (cpu_state)

            // ============================================================
            // FETCH: fill ibuf from I-cache
            // ============================================================
            CPU_FETCH: begin
                // Instruction boundary: maintain previous-boundary stack
                // snapshots and clear ACTIVE once both pointers are inside.
                if (ibuf_len == 5'd0 && !ext_active) begin
                    ds_sel_reloaded <= 1'b0;
                    rs_sel_reloaded <= 1'b0;
                    if (stk_active && !ds_oob && !rs_oob)
                        stk_status[4] <= 1'b0;
                    if (!stk_fault_pending) begin
                        prev_ds <= DS;
                        prev_rs <= SP;
                    end
                end
                // A modifier prefix and its body are one instruction: stack
                // faults and interrupts wait until the body has run.
                // Stack faults take priority ahead of interrupts.
                if (stk_fault_pending && ibuf_len == 5'd0 && !ext_active) begin
                    stk_status <= {1'b1, stk_fault_cause};
                    trap_addr  <= (stk_fault_cause[3:2] != 2'd0) ? SP : DS;
                    R[spsel]   <= sp_clamped;
                    prev_ds    <= (dssel == spsel) ? sp_clamped : DS;
                    prev_rs    <= sp_clamped;
                    ivec_id    <= IRQX_STACK_FAULT;
                    icache_req <= 1'b0;
                    cpu_state  <= CPU_IRQ;
                end else if (irq_pending && ibuf_len == 5'd0 && !ext_active) begin
                    ivec_id  <= {4'd0, irq_vector};
                    // Abandon the CPU-side fetch request while the cache
                    // independently drains any bus request it already owns.
                    icache_req <= 1'b0;
                    cpu_state <= CPU_IRQ;
                end else if (ibuf_len >= 5'd2 && ibuf[0] == 8'hFB &&
                             crypto_is_bare(ibuf[1]) && ibuf_need != 4'd2) begin
                    // EXT.CRYPTO length is selected by its second byte.
                    // Correct the initial three-byte maximum before decode.
                    ibuf_need <= 4'd2;
                end else if (ibuf_len >= 5'd2 && ibuf[0] == 8'hFC &&
                             fp_has_t(ibuf[1]) && ibuf_need != 4'd4) begin
                    // EXT.FP FMA and FMS carry the T byte.
                    ibuf_need <= 4'd4;
                end else if (ibuf_len >= 5'd2 &&
                             mex_has_control_byte(
                                 ibuf[0], ibuf[1],
                                 ext_active && ext_mod == EXT_ETALU) &&
                             ibuf_need == instr_len(ibuf[0], ext_active, ext_mod)) begin
                    // RROT's control byte follows its function byte and any
                    // broadcast register byte.
                    ibuf_need <= instr_len(ibuf[0], ext_active, ext_mod) + 4'd1;
                end else if (ibuf_len >= {1'b0, ibuf_need}) begin
                    cpu_state <= CPU_DECODE;
                end else begin
                    if (!icache_stall) begin
                        icache_req  <= 1'b1;
                        icache_addr <= fetch_pc;
                    end
                    if (icache_hit) begin
                        icache_req <= 1'b0;
                        case (fetch_pc[2:0])
                            3'd0: begin
                                ibuf[ibuf_len+0] <= icache_data[ 7: 0];
                                ibuf[ibuf_len+1] <= icache_data[15: 8];
                                ibuf[ibuf_len+2] <= icache_data[23:16];
                                ibuf[ibuf_len+3] <= icache_data[31:24];
                                ibuf[ibuf_len+4] <= icache_data[39:32];
                                ibuf[ibuf_len+5] <= icache_data[47:40];
                                ibuf[ibuf_len+6] <= icache_data[55:48];
                                ibuf[ibuf_len+7] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd8;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd1: begin
                                ibuf[ibuf_len+0] <= icache_data[15: 8];
                                ibuf[ibuf_len+1] <= icache_data[23:16];
                                ibuf[ibuf_len+2] <= icache_data[31:24];
                                ibuf[ibuf_len+3] <= icache_data[39:32];
                                ibuf[ibuf_len+4] <= icache_data[47:40];
                                ibuf[ibuf_len+5] <= icache_data[55:48];
                                ibuf[ibuf_len+6] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd7;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd2: begin
                                ibuf[ibuf_len+0] <= icache_data[23:16];
                                ibuf[ibuf_len+1] <= icache_data[31:24];
                                ibuf[ibuf_len+2] <= icache_data[39:32];
                                ibuf[ibuf_len+3] <= icache_data[47:40];
                                ibuf[ibuf_len+4] <= icache_data[55:48];
                                ibuf[ibuf_len+5] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd6;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd3: begin
                                ibuf[ibuf_len+0] <= icache_data[31:24];
                                ibuf[ibuf_len+1] <= icache_data[39:32];
                                ibuf[ibuf_len+2] <= icache_data[47:40];
                                ibuf[ibuf_len+3] <= icache_data[55:48];
                                ibuf[ibuf_len+4] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd5;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd4: begin
                                ibuf[ibuf_len+0] <= icache_data[39:32];
                                ibuf[ibuf_len+1] <= icache_data[47:40];
                                ibuf[ibuf_len+2] <= icache_data[55:48];
                                ibuf[ibuf_len+3] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd4;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd5: begin
                                ibuf[ibuf_len+0] <= icache_data[47:40];
                                ibuf[ibuf_len+1] <= icache_data[55:48];
                                ibuf[ibuf_len+2] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd3;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd6: begin
                                ibuf[ibuf_len+0] <= icache_data[55:48];
                                ibuf[ibuf_len+1] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd2;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                            3'd7: begin
                                ibuf[ibuf_len+0] <= icache_data[63:56];
                                ibuf_len <= ibuf_len + 5'd1;
                                fetch_pc <= (fetch_pc & ~64'd7) + 64'd8;
                            end
                        endcase

                        // Compute instruction length from byte0
                        if (ibuf_len == 5'd0) begin
                            case (fetch_pc[2:0])
                                3'd0: ibuf_need <= instr_len(icache_data[ 7:0], ext_active, ext_mod);
                                3'd1: ibuf_need <= instr_len(icache_data[15:8], ext_active, ext_mod);
                                3'd2: ibuf_need <= instr_len(icache_data[23:16], ext_active, ext_mod);
                                3'd3: ibuf_need <= instr_len(icache_data[31:24], ext_active, ext_mod);
                                3'd4: ibuf_need <= instr_len(icache_data[39:32], ext_active, ext_mod);
                                3'd5: ibuf_need <= instr_len(icache_data[47:40], ext_active, ext_mod);
                                3'd6: ibuf_need <= instr_len(icache_data[55:48], ext_active, ext_mod);
                                3'd7: ibuf_need <= instr_len(icache_data[63:56], ext_active, ext_mod);
                            endcase
                        end
                    end
                end
            end

            // ============================================================
            // DECODE + EXECUTE
            // ============================================================
            CPU_DECODE: begin
                R[psel]    <= R[psel] + {60'd0, ibuf_need};
                ibuf_len   <= 5'd0;
                ibuf_need  <= 4'd1;
                fetch_pc   <= R[psel] + {60'd0, ibuf_need};
                icache_req <= 1'b0;
                post_action <= POST_NONE;
                bf_active   <= 1'b0;
                // A memory sub-op belongs to its own instruction; the MEM
                // family and the others that use one set it below.
                mem_sub     <= 4'd0;

                // --------------------------------------------------------
                // EXT prefix (0xF)
                // --------------------------------------------------------
                if (fam == FAM_EXT) begin
                    if (nib == EXT_STRING) begin
                        // EXT.STRING — 3-byte self-contained instruction
                        //   ibuf[1] = sub-op (00–04)
                        //   ibuf[2] = [Rd:4][Rs:4]
                        string_op_r    <= ibuf[1][3:0];
                        string_dst_reg <= {rex_d, ibuf[2][7:4]};
                        string_src_reg <= {rex_s, ibuf[2][3:0]};
                        string_start_r <= 1'b1;
                        ext_active     <= 1'b0;
                        cpu_state      <= CPU_STRING;
                    end else if (nib == EXT_DICT) begin
                        // EXT.DICT — 3-byte instruction (2 for DCLR)
                        //   ibuf[1] = sub-op (00–03)
                        //   ibuf[2] = [Rd:4][Rs:4]  (ignored for DCLR)
                        dict_op_r      <= ibuf[1][3:0];
                        dict_dst_reg   <= {rex_d, ibuf[2][7:4]};
                        dict_src_reg   <= {rex_s, ibuf[2][3:0]};
                        dict_start_r   <= 1'b1;
                        ext_active     <= 1'b0;
                        cpu_state      <= CPU_DICT;
                    end else if (nib == EXT_CRYPTO) begin
                        // EXT.CRYPTO — 2 or 3-byte instruction
                        //   ibuf[1] = sub-op: [7:4]=unit, [3:0]=op
                        //   ibuf[2] = DR or imm8 (3-byte ops only)
                        if ((ibuf[1][7:4] == 4'd0 &&
                             ibuf[1][3:0] > ISA_CRC_FINRAW) ||
                            (ibuf[1][7:4] == 4'd1 &&
                             ibuf[1][3:0] > ISA_SHA_RELEASE)) begin
                            // Reserved CRC/SHA sub-ops are fail-closed
                            // two-byte instructions.
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                            mem_data <= {55'd0, priv_level, flags};
                            flags[6] <= 1'b0;
                            priv_level <= 1'b0;
                            ivec_id <= IRQX_ILLEGAL_OP;
                            post_action <= POST_IRQ_VEC;
                            bus_size <= BUS_DWORD;
                            ext_active <= 1'b0;
                            cpu_state <= CPU_MEM_WRITE;
                        end else begin
                            crypto_unit_r  <= ibuf[1][7:4];
                            crypto_op_r    <= ibuf[1][3:0];
                            crypto_rd_r    <= {rex_d, ibuf[2][7:4]};
                            crypto_rs_r    <= {rex_s, ibuf[2][3:0]};
                            crypto_imm_r   <= ibuf[2];
                            crypto_active  <= 1'b1;
                            ext_active     <= 1'b0;
                            cpu_state      <= CPU_EXECUTE;
                        end
                    end else if (nib == EXT_FP) begin
                        // EXT.FP — FC op DR [T]; reserved encodings and
                        // modes trap after the whole instruction.
                        if (!fp_op_legal(ibuf[1], ibuf[3], fpcsr[2:0])) begin
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                            mem_data <= {55'd0, priv_level, flags};
                            flags[6] <= 1'b0;
                            priv_level <= 1'b0;
                            ivec_id <= IRQX_ILLEGAL_OP;
                            post_action <= POST_IRQ_VEC;
                            bus_size <= BUS_DWORD;
                            ext_active <= 1'b0;
                            cpu_state <= CPU_MEM_WRITE;
                        end else begin
                            fpu_op_r    <= ibuf[1];
                            fpu_a_r     <= R[{rex_d, ibuf[2][7:4]}];
                            fpu_b_r     <= R[{rex_s, ibuf[2][3:0]}];
                            fpu_c_r     <= R[ibuf[3][4:0]];
                            dst_reg     <= {rex_d, ibuf[2][7:4]};
                            fpu_start_r <= 1'b1;
                            ext_active  <= 1'b0;
                            cpu_state   <= CPU_FPU;
                        end
                    end else if (nib >= 4'hD) begin
                        // FD-FF are unassigned: they trap at their
                        // one byte instead of latching as a modifier.
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                            mem_data <= {55'd0, priv_level, flags};
                            flags[6] <= 1'b0;
                            priv_level <= 1'b0;
                            ivec_id <= IRQX_ILLEGAL_OP;
                            post_action <= POST_IRQ_VEC;
                            bus_size <= BUS_DWORD;
                            ext_active <= 1'b0;
                            cpu_state <= CPU_MEM_WRITE;
                    end else if (ext_active) begin
                        // A second modifier prefix is illegal; it traps
                        // after its own byte and discards the first.
                        R[spsel] <= R[spsel] - 64'd8;
                        effective_addr <= R[spsel] - 64'd8;
                        trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                        mem_data <= {55'd0, priv_level, flags};
                        flags[6] <= 1'b0;
                        priv_level <= 1'b0;
                        ivec_id <= IRQX_ILLEGAL_OP;
                        post_action <= POST_IRQ_VEC;
                        bus_size <= BUS_DWORD;
                        ext_active <= 1'b0;
                        cpu_state <= CPU_MEM_WRITE;
                    end else begin
                        ext_active <= 1'b1;
                        ext_mod    <= nib;
                        cpu_state  <= CPU_FETCH;
                    end
                end

                // --------------------------------------------------------
                // SYS (0x0)
                // --------------------------------------------------------
                else if (fam == FAM_SYS) begin
                    ext_active <= 1'b0;
                    case (nib)
                        4'h0: begin                            // IDL
                            idle_wait <= 1'b1;
                            cpu_state <= CPU_HALT;
                        end
                        4'h1: cpu_state <= CPU_FETCH;          // NOP
                        4'h2: cpu_state <= CPU_HALT;           // HALT

                        4'h3: begin // RESET
                            psel <= 5'd3; xsel <= 5'd2; spsel <= 5'd15;
                            dssel <= 5'd14;
                            ds_floor <= 64'd0;
                            ds_top <= 64'hFFFF_FFFF_FFFF_FFFF;
                            rs_floor <= 64'd0;
                            rs_top <= 64'hFFFF_FFFF_FFFF_FFFF;
                            stk_status <= 5'd0;
                            prev_ds <= 64'd0;
                            prev_rs <= 64'd0;
                            ds_sel_reloaded <= 1'b0;
                            rs_sel_reloaded <= 1'b0;
                            flags <= 8'h40; priv_level <= 1'b0;
                            D <= 8'd0; Q <= 1'b0; T <= 16'd0;
                            ivt_base <= 64'd0; ivec_id <= 8'd0;
                            wake_ms <= 64'd0;
                            fetch_pc <= 64'd0;
                            ibuf_len <= 5'd0;
                            ibuf_need <= 4'd1;
                            icache_req <= 1'b0;
                            icache_enabled <= 1'b1;
                            icache_inv_all <= 1'b1;
                            R[0] <= 64'd0; R[1] <= 64'd0; R[2] <= 64'd0; R[3] <= 64'd0;
                            R[4] <= 64'd0; R[5] <= 64'd0; R[6] <= 64'd0; R[7] <= 64'd0;
                            R[8] <= 64'd0; R[9] <= 64'd0; R[10]<= 64'd0; R[11]<= 64'd0;
                            R[12]<= 64'd0; R[13]<= 64'd0; R[14]<= 64'd0; R[15]<= 64'd0;
                            R[16]<= 64'd0; R[17]<= 64'd0; R[18]<= 64'd0; R[19]<= 64'd0;
                            R[20]<= 64'd0; R[21]<= 64'd0; R[22]<= 64'd0; R[23]<= 64'd0;
                            R[24]<= 64'd0; R[25]<= 64'd0; R[26]<= 64'd0; R[27]<= 64'd0;
                            R[28]<= 64'd0; R[29]<= 64'd0; R[30]<= 64'd0; R[31]<= 64'd0;
                            cpu_state <= CPU_FETCH;
                        end

                        4'h4: begin // RTI
                            // A whole qword, with none of the last load's
                            // width, sign or address advance (mem_sub).
                            effective_addr <= R[spsel];
                            R[spsel]    <= R[spsel] + 64'd8;
                            dst_reg     <= psel;
                            mem_sub     <= 4'h0;
                            bus_size    <= BUS_DWORD;
                            post_action <= POST_RTI_POP2;
                            cpu_state   <= CPU_MEM_READ;
                        end

                        4'h5: begin // RET (1802)
                            effective_addr <= R[spsel];
                            R[spsel] <= R[spsel] + 64'd8;
                            dst_reg  <= 5'd0;
                            mem_sub  <= 4'h5;
                            cpu_state <= CPU_MEM_READ;
                        end

                        4'h6: begin // DIS
                            effective_addr <= R[spsel];
                            R[spsel] <= R[spsel] + 64'd8;
                            dst_reg  <= 5'd0;
                            mem_sub  <= 4'hB;
                            cpu_state <= CPU_MEM_READ;
                        end

                        4'h7: begin // MARK
                            T <= {3'b0, xsel, 3'b0, psel};
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            mem_data <= {48'd0, 3'b0, xsel, 3'b0, psel};
                            xsel <= psel;
                            cpu_state <= CPU_MEM_WRITE;
                        end

                        4'h8: begin // SAV
                            effective_addr <= R[xsel];
                            mem_data <= {48'd0, T};
                            bus_size <= BUS_HALF;
                            cpu_state <= CPU_MEM_WRITE;
                        end

                        4'h9: begin Q <= 1'b1; cpu_state <= CPU_FETCH; end  // SEQ
                        4'hA: begin Q <= 1'b0; cpu_state <= CPU_FETCH; end  // REQ
                        4'hB: begin flags[6] <= 1'b1; cpu_state <= CPU_FETCH; end  // EI
                        4'hC: begin flags[6] <= 1'b0; cpu_state <= CPU_FETCH; end  // DI

                        4'hD: begin // CALL.L Rn
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            mem_data <= R[psel] + {60'd0, ibuf_need};
                            R[psel]  <= R[src5];
                            fetch_pc <= R[src5];
                            bus_size <= BUS_DWORD;
                            cpu_state <= CPU_MEM_WRITE;
                        end

                        4'hE: begin // RET.L
                            effective_addr <= R[spsel];
                            R[spsel] <= R[spsel] + 64'd8;
                            dst_reg  <= psel;
                            mem_sub  <= 4'h0;   // a plain qword load
                            bus_size <= BUS_DWORD;
                            cpu_state <= CPU_MEM_READ;
                        end

                        4'hF: begin // TRAP
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                            mem_data <= {55'd0, priv_level, flags};
                            flags[6] <= 1'b0;
                            priv_level <= 1'b0;
                            ivec_id <= IRQX_SW_TRAP;
                            post_action <= POST_IRQ_VEC;
                            bus_size <= BUS_DWORD;
                            cpu_state <= CPU_MEM_WRITE;
                        end
                    endcase
                end

                // --------------------------------------------------------
                // INC (0x1)
                // --------------------------------------------------------
                else if (fam == FAM_INC) begin
                    ext_active <= 1'b0;
                    R[nib5] <= R[nib5] + 64'd1;
                    cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // DEC (0x2)
                // --------------------------------------------------------
                else if (fam == FAM_DEC) begin
                    ext_active <= 1'b0;
                    R[nib5] <= R[nib5] - 64'd1;
                    cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // BR (0x3)
                // --------------------------------------------------------
                else if (fam == FAM_BR) begin
                    ext_active <= 1'b0;
                    if (ext_active && ext_mod == EXT_SKIP) begin
                        if (cond_eval(nib, flags, Q, ef_flags)) begin
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + {60'd0, ibuf_need};
                            cpu_state   <= CPU_SKIP;
                        end else
                            cpu_state <= CPU_FETCH;
                    end else begin
                        if (cond_eval(nib, flags, Q, ef_flags)) begin
                            R[psel]  <= R[psel] + {{56{ibuf[1][7]}}, ibuf[1]}
                                        + {60'd0, ibuf_need};
                            fetch_pc <= R[psel] + {{56{ibuf[1][7]}}, ibuf[1]}
                                        + {60'd0, ibuf_need};
                        end
                        cpu_state <= CPU_FETCH;
                    end
                end

                // --------------------------------------------------------
                // LBR (0x4)
                // --------------------------------------------------------
                else if (fam == FAM_LBR) begin
                    ext_active <= 1'b0;
                    if (cond_eval(nib, flags, Q, ef_flags)) begin
                        R[psel]  <= R[psel] + {{48{ibuf[1][7]}}, ibuf[1], ibuf[2]}
                                    + {60'd0, ibuf_need};
                        fetch_pc <= R[psel] + {{48{ibuf[1][7]}}, ibuf[1], ibuf[2]}
                                    + {60'd0, ibuf_need};
                    end
                    cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // MEM (0x5) — 16 sub-ops
                // --------------------------------------------------------
                else if (fam == FAM_MEM) begin
                    ext_active <= 1'b0;
                    dst_reg <= dst5;
                    src_reg <= src5;
                    mem_sub <= nib;
                    case (nib)
                        4'h0: begin effective_addr<=R[src5]; bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_READ; end
                        4'h1: begin effective_addr<=R[src5]; bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_READ; end
                        4'h2: begin effective_addr<=R[xsel];         bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_READ; end
                        4'h3: begin effective_addr<=R[xsel];         bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_READ; end
                        4'h4: begin effective_addr<=R[dst5]; mem_data<=R[src5]; bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_WRITE; end
                        4'h5: begin effective_addr<=R[xsel]; mem_data<=R[dst5]; bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_WRITE; end
                        4'h6: begin effective_addr<=R[src5]; bus_size<=BUS_BYTE;  cpu_state<=CPU_MEM_READ; end
                        4'h7: begin effective_addr<=R[dst5]; mem_data<={56'd0,R[src5][7:0]}; bus_size<=BUS_BYTE; cpu_state<=CPU_MEM_WRITE; end
                        4'h8: begin effective_addr<=R[src5]; bus_size<=BUS_HALF;  cpu_state<=CPU_MEM_READ; end
                        4'h9: begin effective_addr<=R[dst5]; mem_data<={48'd0,R[src5][15:0]}; bus_size<=BUS_HALF; cpu_state<=CPU_MEM_WRITE; end
                        4'hA: begin effective_addr<=R[src5]; bus_size<=BUS_WORD;  cpu_state<=CPU_MEM_READ; end
                        4'hB: begin effective_addr<=R[dst5]; mem_data<={32'd0,R[src5][31:0]}; bus_size<=BUS_WORD; cpu_state<=CPU_MEM_WRITE; end
                        4'hC: begin effective_addr<=R[src5]; bus_size<=BUS_BYTE;  cpu_state<=CPU_MEM_READ; end
                        4'hD: begin effective_addr<=R[src5]; bus_size<=BUS_HALF;  cpu_state<=CPU_MEM_READ; end
                        4'hE: begin effective_addr<=R[src5]; bus_size<=BUS_WORD;  cpu_state<=CPU_MEM_READ; end
                        4'hF: begin
                            effective_addr <= R[src5] + ({{56{ibuf[2][7]}}, ibuf[2]} << 3);
                            bus_size <= BUS_DWORD; cpu_state <= CPU_MEM_READ;
                        end
                    endcase
                end

                // --------------------------------------------------------
                // IMM (0x6) — 16 sub-ops
                // --------------------------------------------------------
                else if (fam == FAM_IMM) begin
                    dst_reg <= dst5;
                    if (ext_active && ext_mod == EXT_IMM64 && nib == 4'h0) begin
                        // EXT.IMM64 changes LDI alone; before any other IMM
                        // operation it is consumed with no effect.
                        R[dst5] <= {ibuf[9], ibuf[8], ibuf[7], ibuf[6],
                                             ibuf[5], ibuf[4], ibuf[3], ibuf[2]};
                        ext_active <= 1'b0;
                        cpu_state  <= CPU_FETCH;
                    end else begin
                        ext_active <= 1'b0;
                        case (nib)
                            4'h0: begin R[dst5] <= {56'd0, ibuf[2]}; cpu_state <= CPU_FETCH; end
                            4'h1: begin R[dst5][63:48] <= {ibuf[3], ibuf[2]}; cpu_state <= CPU_FETCH; end
                            4'h2: begin alu_a<=R[dst5]; alu_b<={{56{ibuf[2][7]}},ibuf[2]}; alu_op<=ALU_ADD; cpu_state<=CPU_EXECUTE; end
                            4'h3: begin alu_a<=R[dst5]; alu_b<={56'd0,ibuf[2]}; alu_op<=ALU_AND; cpu_state<=CPU_EXECUTE; end
                            4'h4: begin alu_a<=R[dst5]; alu_b<={56'd0,ibuf[2]}; alu_op<=ALU_OR;  cpu_state<=CPU_EXECUTE; end
                            4'h5: begin alu_a<=R[dst5]; alu_b<={56'd0,ibuf[2]}; alu_op<=ALU_XOR; cpu_state<=CPU_EXECUTE; end
                            4'h6: begin alu_a<=R[dst5]; alu_b<={{56{ibuf[2][7]}},ibuf[2]}; alu_op<=ALU_CMP; cpu_state<=CPU_EXECUTE; end
                            4'h7: begin alu_a<=R[dst5]; alu_b<={{56{ibuf[2][7]}},ibuf[2]}; alu_op<=ALU_SUB; cpu_state<=CPU_EXECUTE; end
                            4'h8: begin R[dst5] <= R[dst5] << ibuf[1][3:0]; cpu_state <= CPU_FETCH; end
                            4'h9: begin R[dst5] <= R[dst5] >> ibuf[1][3:0]; cpu_state <= CPU_FETCH; end
                            4'hA: begin R[dst5] <= $signed(R[dst5]) >>> ibuf[1][3:0]; cpu_state <= CPU_FETCH; end
                            4'hB: begin
                                if (ibuf[1][3:0] != 0)
                                    R[dst5] <= (R[dst5] << ibuf[1][3:0])
                                                     | (R[dst5] >> (7'd64 - {3'd0, ibuf[1][3:0]}));
                                cpu_state <= CPU_FETCH;
                            end
                            4'hC: begin D <= R[dst5][7:0];  cpu_state <= CPU_FETCH; end
                            4'hD: begin D <= R[dst5][15:8]; cpu_state <= CPU_FETCH; end
                            4'hE: begin R[dst5][7:0]  <= D; cpu_state <= CPU_FETCH; end
                            4'hF: begin R[dst5][15:8] <= D; cpu_state <= CPU_FETCH; end
                        endcase
                    end
                end

                // --------------------------------------------------------
                // ALU (0x7) — 16 sub-ops
                // --------------------------------------------------------
                else if (fam == FAM_ALU) begin
                    ext_active <= 1'b0;
                    dst_reg <= dst5;
                    src_reg <= src5;
                    alu_a   <= R[dst5];
                    alu_b   <= R[src5];
                    case (nib)
                        4'h0: alu_op <= ALU_ADD;  4'h1: alu_op <= ALU_ADC;
                        4'h2: alu_op <= ALU_SUB;  4'h3: alu_op <= ALU_SBB;
                        4'h4: alu_op <= ALU_AND;  4'h5: alu_op <= ALU_OR;
                        4'h6: alu_op <= ALU_XOR;  4'h7: alu_op <= ALU_CMP;
                        4'h8: alu_op <= ALU_MOV;  4'h9: alu_op <= ALU_NOT;
                        4'hA: alu_op <= ALU_NEG;  4'hB: alu_op <= ALU_SHL;
                        4'hC: alu_op <= ALU_SHR;  4'hD: alu_op <= ALU_SAR;
                        4'hE: alu_op <= ALU_ROL;  4'hF: alu_op <= ALU_ROR;
                    endcase
                    cpu_state <= CPU_EXECUTE;
                end

                // --------------------------------------------------------
                // MEMALU (0x8) — 1802 heritage D-register ops
                // --------------------------------------------------------
                else if (fam == FAM_MEMALU) begin
                    ext_active <= 1'b0;
                    memalu_sub <= nib;
                    case (nib)
                            4'hE: begin R[xsel] <= R[xsel]+64'd1; cpu_state<=CPU_FETCH; end // IRX
                            4'h6: begin // SHR.D
                                flags[1] <= D[0]; D <= {1'b0, D[7:1]};
                                flags[0] <= ({1'b0, D[7:1]} == 8'd0);
                                cpu_state <= CPU_FETCH;
                            end
                            4'hA: begin // SHRC.D
                                flags[1] <= D[0]; D <= {flags[1], D[7:1]};
                                flags[0] <= ({flags[1], D[7:1]} == 8'd0);
                                cpu_state <= CPU_FETCH;
                            end
                            4'h9: begin // STXI — M(R(X)) ← D, R(X) ← R(X)+1
                                effective_addr <= R[xsel];
                                mem_data <= {56'd0, D};
                                bus_size <= BUS_BYTE;
                                R[xsel] <= R[xsel] + 64'd1;
                                cpu_state <= CPU_MEM_WRITE;
                            end
                            4'hB: begin // STXD.D — M(R(X)) ← D, R(X) ← R(X)-1
                                effective_addr <= R[xsel];
                                mem_data <= {56'd0, D};
                                bus_size <= BUS_BYTE;
                                R[xsel] <= R[xsel] - 64'd1;
                                cpu_state <= CPU_MEM_WRITE;
                            end
                            4'hC: begin // SHL.D
                                flags[1] <= D[7]; D <= {D[6:0], 1'b0};
                                flags[0] <= ({D[6:0], 1'b0} == 8'd0);
                                cpu_state <= CPU_FETCH;
                            end
                            4'hD: begin // SHLC.D
                                flags[1] <= D[7]; D <= {D[6:0], flags[1]};
                                flags[0] <= ({D[6:0], flags[1]} == 8'd0);
                                cpu_state <= CPU_FETCH;
                            end
                            default: begin
                                effective_addr <= R[xsel];
                                bus_size <= BUS_BYTE;
                                cpu_state <= CPU_MEMALU_RD;
                            end
                        endcase
                end

                // --------------------------------------------------------
                // IO (0x9) — 64-bit native (or 8-bit under F7 EXT.IO8)
                //   Single-arbitration bus-snooped RAM <-> Port transfer.
                // --------------------------------------------------------
                else if (fam == FAM_IO) begin
                    ext_active <= 1'b0;
                    if ((nib >= 4'd1 && nib <= 4'd7) || nib >= 4'd9) begin
                        io_port        <= nib[2:0];
                        io_is_inp      <= nib[3];
                        io_is_byte     <= (ext_active && ext_mod == EXT_IO8);
                        effective_addr <= R[xsel];
                        bus_size       <= (ext_active && ext_mod == EXT_IO8)
                                        ? BUS_BYTE : BUS_DWORD;
                        cpu_state      <= CPU_IO;
                    end else
                        cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // SEP (0xA)
                // --------------------------------------------------------
                else if (fam == FAM_SEP) begin
                    ext_active <= 1'b0;
                    psel <= nib5; fetch_pc <= R[nib5];
                    cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // SEX (0xB)
                // --------------------------------------------------------
                else if (fam == FAM_SEX) begin
                    ext_active <= 1'b0;
                    xsel <= nib5; cpu_state <= CPU_FETCH;
                end

                // --------------------------------------------------------
                // MULDIV (0xC) — hardware multiply/divide
                // --------------------------------------------------------
                else if (fam == FAM_MULDIV) begin
                    ext_active <= 1'b0;
                    dst_reg <= dst5;
                    src_reg <= src5;
                    div_done_r <= 1'b0;
                    case (nib)
                        4'h0: begin // SMUL low
                            mul_op_a <= R[dst5];
                            mul_op_b <= R[src5];
                            mul_is_signed_r <= 1'b1;
                            mul_start_r <= 1'b1;
                            cpu_state <= CPU_MULDIV;
                        end
                        4'h1: begin // SMUL high
                            mul_op_a <= R[dst5];
                            mul_op_b <= R[src5];
                            mul_is_signed_r <= 1'b1;
                            mul_start_r <= 1'b1;
                            mem_sub <= 4'h1; cpu_state <= CPU_MULDIV;
                        end
                        4'h2: begin // UMUL low
                            mul_op_a <= R[dst5];
                            mul_op_b <= R[src5];
                            mul_is_signed_r <= 1'b0;
                            mul_start_r <= 1'b1;
                            cpu_state <= CPU_MULDIV;
                        end
                        4'h3: begin // UMUL high
                            mul_op_a <= R[dst5];
                            mul_op_b <= R[src5];
                            mul_is_signed_r <= 1'b0;
                            mul_start_r <= 1'b1;
                            mem_sub <= 4'h1; cpu_state <= CPU_MULDIV;
                        end
                        4'h4: begin // DIV (signed)
                            if (R[src5] == 64'd0) begin
                                ivec_id <= IRQX_DIV_ZERO; cpu_state <= CPU_IRQ;
                            end else begin
                                div_signed_op <= 1'b1;
                                div_dividend  <= R[dst5][63]
                                    ? (~R[dst5] + 64'd1) : R[dst5];
                                div_divisor   <= R[src5][63]
                                    ? (~R[src5] + 64'd1) : R[src5];
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                div_cycle     <= 7'd0;
                                div_active    <= 1'b1;
                                div_op_nib    <= 4'h4;
                                cpu_state     <= CPU_MULDIV;
                            end
                        end
                        4'h5: begin // UDIV
                            if (R[src5] == 64'd0) begin
                                ivec_id <= IRQX_DIV_ZERO; cpu_state <= CPU_IRQ;
                            end else begin
                                div_signed_op <= 1'b0;
                                div_dividend  <= R[dst5];
                                div_divisor   <= R[src5];
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                div_cycle     <= 7'd0;
                                div_active    <= 1'b1;
                                div_op_nib    <= 4'h5;
                                cpu_state     <= CPU_MULDIV;
                            end
                        end
                        4'h6: begin // MOD (signed)
                            if (R[src5] == 64'd0) begin
                                ivec_id <= IRQX_DIV_ZERO; cpu_state <= CPU_IRQ;
                            end else begin
                                div_signed_op <= 1'b1;
                                div_dividend  <= R[dst5][63]
                                    ? (~R[dst5] + 64'd1) : R[dst5];
                                div_divisor   <= R[src5][63]
                                    ? (~R[src5] + 64'd1) : R[src5];
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                div_cycle     <= 7'd0;
                                div_active    <= 1'b1;
                                div_op_nib    <= 4'h6;
                                cpu_state     <= CPU_MULDIV;
                            end
                        end
                        4'h7: begin // UMOD
                            if (R[src5] == 64'd0) begin
                                ivec_id <= IRQX_DIV_ZERO; cpu_state <= CPU_IRQ;
                            end else begin
                                div_signed_op <= 1'b0;
                                div_dividend  <= R[dst5];
                                div_divisor   <= R[src5];
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                div_cycle     <= 7'd0;
                                div_active    <= 1'b1;
                                div_op_nib    <= 4'h7;
                                cpu_state     <= CPU_MULDIV;
                            end
                        end
                        // ------------------------------------------------
                        // Bitfield ALU — sub-ops 0x8–0xF (single-cycle)
                        // ------------------------------------------------
                        4'h8: begin // POPCNT — D ← popcount(Rs)
                            bf_op <= BF_POPCNT; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'h9: begin // CLZ — D ← clz(Rs)
                            bf_op <= BF_CLZ; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hA: begin // CTZ — D ← ctz(Rs)
                            bf_op <= BF_CTZ; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hB: begin // BITREV — D ← bitrev(Rs)
                            bf_op <= BF_BITREV; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hC: begin // BEXT — D ← pext(Rs, Rd)
                            bf_op <= BF_BEXT; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hD: begin // BDEP — D ← pdep(Rd, Rs)
                            bf_op <= BF_BDEP; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hE: begin // RORI — D ← rotr(Rd, imm6)
                            bf_op <= BF_RORI; bf_a <= R[dst5]; bf_b <= 64'd0; bf_imm <= ibuf[2][5:0];
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        4'hF: begin // BSWAP — D ← bswap(Rs)
                            bf_op <= BF_BSWAP; bf_a <= R[dst5]; bf_b <= R[src5]; bf_imm <= 6'd0;
                            bf_active <= 1'b1; dst_reg <= dst5; cpu_state <= CPU_EXECUTE;
                        end
                        default: cpu_state <= CPU_FETCH;
                    endcase
                end

                // --------------------------------------------------------
                // CSR (0xD) — full CSR space
                // --------------------------------------------------------
                else if (fam == FAM_CSR) begin
                    ext_active <= 1'b0;
                    cpu_state  <= CPU_FETCH;
                    if (nib[3]) begin
                        // CSRW
                        csr_wen   <= 1'b1;
                        csr_addr  <= ibuf[1];
                        csr_wdata <= R[nib[2:0]];
                        case (ibuf[1])
                            CSR_TACC_STATUS: begin
                                // Read-only; do not leak this write onto the
                                // legacy tile CSR path.
                                csr_wen <= 1'b0;
                            end
                            CSR_TACC_CTL: begin
                                csr_wen <= 1'b0;
                                if (priv_level && R[nib[2:0]][0]) begin
                                    // FORCE_RELEASE is the deliberately narrow
                                    // privilege check retained by the TACC ISA.
                                    tacc_ctl_valid <= 1'b0;
                                    R[spsel] <= R[spsel] - 64'd8;
                                    effective_addr <= R[spsel] - 64'd8;
                                    trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                                    mem_data <= {55'd0, priv_level, flags};
                                    flags[6] <= 1'b0;
                                    priv_level <= 1'b0;
                                    ivec_id <= IRQX_PRIV;
                                    post_action <= POST_IRQ_VEC;
                                    bus_size <= BUS_DWORD;
                                    cpu_state <= CPU_MEM_WRITE;
                                end else begin
                                    tacc_ctl_valid <= 1'b1;
                                    tacc_ctl_wdata <= R[nib[2:0]];
                                    cpu_state <= CPU_CSR_WAIT;
                                end
                            end
                            CSR_FLAGS:    flags    <= R[nib[2:0]][7:0];
                            CSR_PSEL:     psel     <= R[nib[2:0]][4:0];
                            CSR_XSEL:     xsel     <= R[nib[2:0]][4:0];
                            CSR_SPSEL: begin
                                spsel           <= R[nib[2:0]][4:0];
                                rs_sel_reloaded <= 1'b1;
                            end
                            CSR_IVTBASE:  ivt_base <= R[nib[2:0]];
                            CSR_D:        D        <= R[nib[2:0]][7:0];
                            CSR_DF:       flags[1] <= R[nib[2:0]][0];
                            CSR_QREG:     Q        <= R[nib[2:0]][0];
                            CSR_TREG:     T        <= R[nib[2:0]][15:0];
                            CSR_IE:       flags[6] <= R[nib[2:0]][0];
                            CSR_PRIV:     priv_level <= R[nib[2:0]][0];  // inert — no enforcement
                            CSR_MPU_BASE: mpu_base   <= R[nib[2:0]];
                            CSR_MPU_LIMIT:mpu_limit  <= R[nib[2:0]];
                            CSR_FPCSR:    fpcsr      <= {R[nib[2:0]][8:4], 1'b0,
                                                         R[nib[2:0]][2:0]};
                            CSR_IVEC_ID:  ivec_id  <= R[nib[2:0]][7:0];
                            CSR_WAKE_MS:  wake_ms  <= R[nib[2:0]];
                            CSR_DS_FLOOR: begin
                                ds_floor <= R[nib[2:0]];
                                csr_wen  <= 1'b0;
                            end
                            CSR_DS_TOP: begin
                                ds_top   <= R[nib[2:0]];
                                csr_wen  <= 1'b0;
                            end
                            CSR_RS_FLOOR: begin
                                rs_floor <= R[nib[2:0]];
                                csr_wen  <= 1'b0;
                            end
                            CSR_RS_TOP: begin
                                rs_top   <= R[nib[2:0]];
                                csr_wen  <= 1'b0;
                            end
                            CSR_STK_STATUS: begin
                                // Read-only; ignore writes cleanly.
                                csr_wen  <= 1'b0;
                            end
                            CSR_DSSEL: begin
                                dssel           <= R[nib[2:0]][4:0];
                                ds_sel_reloaded <= 1'b1;
                                csr_wen         <= 1'b0;
                            end
                            CSR_PERF_CTRL: begin
                                perf_enable <= R[nib[2:0]][0];
                                if (R[nib[2:0]][1]) begin
                                    perf_cycles <= 64'd0; perf_stalls  <= 64'd0;
                                    perf_tileops<= 64'd0; perf_extmem  <= 64'd0;
                                end
                            end
                            CSR_BIST_CMD: begin
                                if (R[nib[2:0]][1:0] != 2'd0 && bist_status != 2'd1) begin
                                    bist_status  <= 2'd1; bist_fail_addr <= 64'd0;
                                    bist_fail_data <= 64'd0; bist_pattern <= R[nib[2:0]][1:0];
                                    bist_phase <= 3'd0; bist_addr_cnt <= 20'd0;
                                    bist_running <= 1'b1; cpu_state <= CPU_BIST;
                                end
                            end
                            CSR_TILE_SELFTEST: begin
                                if (R[nib[2:0]][0] && tile_selftest != 2'd1) begin
                                    tile_selftest <= 2'd1; tile_st_detail <= 8'd0;
                                    tile_st_cnt <= 6'd32;
                                end
                            end
                            CSR_CRC_ACC:  crc_acc  <= R[nib[2:0]];
                            CSR_CRC_MODE:
                                crc_mode <= (R[nib[2:0]] == 64'd1) ? 3'd1
                                          : (R[nib[2:0]] == 64'd2) ? 3'd2
                                          : (R[nib[2:0]] == 64'd4) ? 3'd4
                                          : (R[nib[2:0]] == 64'd5) ? 3'd5
                                          : (R[nib[2:0]] == 64'd6) ? 3'd6
                                          :                               3'd0;
                            CSR_TSRC0:    sha_tsrc0  <= R[nib[2:0]];
                            CSR_SHA_MODE: sha_mode   <= R[nib[2:0]][1:0];
                            CSR_SHA_MSGLEN:    sha_msglen_lo <= R[nib[2:0]];
                            CSR_SHA_MSGLEN_HI: sha_msglen_hi <= R[nib[2:0]];
                            CSR_ICACHE_CTRL: begin
                                icache_enabled <= R[nib[2:0]][0];
                                if (R[nib[2:0]][1]) icache_inv_all <= 1'b1;
                            end
                            CSR_DMA_RING_BASE: dma_ring_base <= R[nib[2:0]];
                            CSR_DMA_RING_SIZE: dma_ring_size <= R[nib[2:0]];
                            CSR_DMA_HEAD:      dma_head      <= R[nib[2:0]];
                            CSR_DMA_TAIL:      dma_tail      <= R[nib[2:0]];
                            CSR_DMA_STATUS:    dma_status    <= R[nib[2:0]];
                            CSR_DMA_CTRL: begin
                                dma_ctrl <= R[nib[2:0]];
                                if (R[nib[2:0]][1]) begin
                                    dma_head <= 64'd0; dma_tail <= 64'd0; dma_status <= 64'd0;
                                end
                            end
                            default: ;
                        endcase
                    end else begin
                        // CSRR
                        case (ibuf[1])
                            CSR_TACC_STATUS: R[nib[2:0]] <= tacc_status;
                            CSR_TACC_CTL:    R[nib[2:0]] <= 64'd0;
                            CSR_FLAGS:       R[nib[2:0]] <= {56'd0, flags};
                            CSR_PSEL:        R[nib[2:0]] <= {59'd0, psel};
                            CSR_XSEL:        R[nib[2:0]] <= {59'd0, xsel};
                            CSR_SPSEL:       R[nib[2:0]] <= {59'd0, spsel};
                            CSR_IVTBASE:     R[nib[2:0]] <= ivt_base;
                            CSR_D:           R[nib[2:0]] <= {56'd0, D};
                            CSR_DF:          R[nib[2:0]] <= {63'd0, flags[1]};
                            CSR_QREG:        R[nib[2:0]] <= {63'd0, Q};
                            CSR_TREG:        R[nib[2:0]] <= {48'd0, T};
                            CSR_IE:          R[nib[2:0]] <= {63'd0, flags[6]};
                            CSR_PRIV:        R[nib[2:0]] <= {63'd0, priv_level};
                            CSR_MPU_BASE:    R[nib[2:0]] <= mpu_base;
                            CSR_MPU_LIMIT:   R[nib[2:0]] <= mpu_limit;
                            CSR_FPCSR:       R[nib[2:0]] <= {55'd0, fpcsr};
                            CSR_COREID:      R[nib[2:0]] <= {{(64-CORE_ID_W){1'b0}}, core_id};
                            CSR_MBOX:        R[nib[2:0]] <= ipi_pending;
                            CSR_IPIACK:      R[nib[2:0]] <= 64'd0;
                            CSR_NCORES:      R[nib[2:0]] <= 64'd16;  // updated at SoC level
                            CSR_IVEC_ID:     R[nib[2:0]] <= {56'd0, ivec_id};
                            CSR_TRAP_ADDR:   R[nib[2:0]] <= trap_addr;
                            CSR_WAKE_MS:     R[nib[2:0]] <= wake_ms;
                            CSR_DS_FLOOR:    R[nib[2:0]] <= ds_floor;
                            CSR_DS_TOP:      R[nib[2:0]] <= ds_top;
                            CSR_RS_FLOOR:    R[nib[2:0]] <= rs_floor;
                            CSR_RS_TOP:      R[nib[2:0]] <= rs_top;
                            CSR_STK_STATUS:  R[nib[2:0]] <= {59'd0, stk_status};
                            CSR_DSSEL:       R[nib[2:0]] <= {59'd0, dssel};
                            CSR_MEGAPAD_SZ:  R[nib[2:0]] <= mem_size_bytes;
                            CSR_CPUID:       R[nib[2:0]] <= 64'h4D50_3634_0001_4350; // "MP64" v1 "CP"
                            CSR_PERF_CYCLES: R[nib[2:0]] <= perf_cycles;
                            CSR_PERF_STALLS: R[nib[2:0]] <= perf_stalls;
                            CSR_PERF_TILEOPS:R[nib[2:0]] <= perf_tileops;
                            CSR_PERF_EXTMEM: R[nib[2:0]] <= perf_extmem;
                            CSR_PERF_CTRL:   R[nib[2:0]] <= {63'd0, perf_enable};
                            CSR_BIST_STATUS: R[nib[2:0]] <= {62'd0, bist_status};
                            CSR_BIST_FAIL_ADDR: R[nib[2:0]] <= bist_fail_addr;
                            CSR_BIST_FAIL_DATA: R[nib[2:0]] <= bist_fail_data;
                            CSR_TILE_SELFTEST:  R[nib[2:0]] <= {62'd0, tile_selftest};
                            CSR_TILE_ST_DETAIL: R[nib[2:0]] <= {56'd0, tile_st_detail};
                            CSR_ICACHE_CTRL: R[nib[2:0]] <= {63'd0, icache_enabled};
                            CSR_ICACHE_HITS: R[nib[2:0]] <= icache_stat_hits;
                            CSR_ICACHE_MISSES:R[nib[2:0]] <= icache_stat_misses;
                            CSR_DMA_RING_BASE: R[nib[2:0]] <= dma_ring_base;
                            CSR_DMA_RING_SIZE: R[nib[2:0]] <= dma_ring_size;
                            CSR_DMA_HEAD:    R[nib[2:0]] <= dma_head;
                            CSR_DMA_TAIL:    R[nib[2:0]] <= dma_tail;
                            CSR_DMA_STATUS:  R[nib[2:0]] <= dma_status;
                            CSR_DMA_CTRL:    R[nib[2:0]] <= dma_ctrl;
                            CSR_CRC_ACC:     R[nib[2:0]] <= crc_acc;
                            CSR_CRC_MODE:    R[nib[2:0]] <= {61'd0, crc_mode};
                            CSR_ACC0:        R[nib[2:0]] <= legacy_acc_state[0*64 +: 64];
                            CSR_ACC1:        R[nib[2:0]] <= legacy_acc_state[1*64 +: 64];
                            CSR_ACC2:        R[nib[2:0]] <= legacy_acc_state[2*64 +: 64];
                            CSR_ACC3:        R[nib[2:0]] <= legacy_acc_state[3*64 +: 64];
                            CSR_SHA_MODE:    R[nib[2:0]] <= {62'd0, sha_mode};
                            CSR_SHA_MSGLEN:  R[nib[2:0]] <= sha_msglen_lo;
                            CSR_SHA_MSGLEN_HI: R[nib[2:0]] <= sha_msglen_hi;
                            default:         R[nib[2:0]] <= csr_rdata;
                        endcase
                    end
                end

                // --------------------------------------------------------
                // MEX (0xE) — tile engine dispatch
                // --------------------------------------------------------
                else if (fam == FAM_MEX) begin
                    mex_funct_byte <= ibuf[1];
                    ext_active     <= 1'b0;
                    if (
                        // An immediate source makes the function byte data,
                        // so only 0x06, the absent immediate TAMAC form,
                        // traps there.  Otherwise TAMAC is canonical only
                        // with zero upper bits and function 7 is reserved.
                        (ibuf[0][1:0] == MEX_TMUL &&
                         ((ibuf[0][3:2] == 2'd2) ?
                          (ibuf[1] == 8'h06) :
                          ((ibuf[1][2:0] == TMUL_TAMAC &&
                            ibuf[1][7:3] != 5'd0) ||
                           ibuf[1][2:0] == 3'd7))) ||
                        // EXT.8 TSYS functions 2-6 are the lifecycle
                        // namespace. They require selector zero and an exact
                        // function byte; function 7 remains reserved.
                        (ext_active && ext_mod == EXT_ETALU &&
                         ibuf[0][1:0] == MEX_TSYS &&
                         (((ibuf[1][2:0] >= 3'd2) &&
                           (ibuf[1][2:0] <= 3'd6) &&
                           (ibuf[0][3:2] != 2'd0 ||
                            ibuf[1][7:3] != 5'd0)) ||
                          ibuf[1][2:0] == 3'd7))
                    ) begin
                        mex_valid <= 1'b0;
                        R[spsel] <= R[spsel] - 64'd8;
                        effective_addr <= R[spsel] - 64'd8;
                        trap_return_pc <= R[psel] + {60'd0, ibuf_need};
                        mem_data <= {55'd0, priv_level, flags};
                        flags[6] <= 1'b0;
                        priv_level <= 1'b0;
                        ivec_id <= IRQX_ILLEGAL_OP;
                        post_action <= POST_IRQ_VEC;
                        bus_size <= BUS_DWORD;
                        cpu_state <= CPU_MEM_WRITE;
                    end else begin
                        mex_valid      <= 1'b1;
                        mex_ss         <= ibuf[0][3:2];
                        mex_op         <= ibuf[0][1:0];
                        // An immediate source (SS=2) uses the function
                        // byte as its data and forces function zero.
                        mex_funct      <= (ibuf[0][3:2] == 2'd2) ?
                                          3'd0 : ibuf[1][2:0];
                        mex_gpr_val    <= (ibuf[0][3:2] == 2'd1) ? R[ibuf[2][3:0]] : 64'd0;
                        // SS=2: the function byte is the immediate.
                        // Otherwise imm8 is RROT's control byte, after the
                        // broadcast register byte when SS=1.
                        mex_imm8       <= (ibuf[0][3:2] == 2'd2) ? ibuf[1] :
                                          (ibuf[0][3:2] == 2'd1) ? ibuf[3] :
                                          ibuf[2];
                        mex_ext_mod    <= ext_mod;
                        mex_ext_active <= ext_active;
                        cpu_state      <= CPU_MEX_WAIT;
                    end
                end

                // --------------------------------------------------------
                // Unknown — skip
                // --------------------------------------------------------
                else begin
                    ext_active <= 1'b0;
                    cpu_state  <= CPU_FETCH;
                end
            end

            // ============================================================
            // EXECUTE: ALU / Bitfield writeback
            // ============================================================
            CPU_EXECUTE: begin
                if (crypto_active) begin
                    // CRC / crypto writeback (unit 0)
                    if (crypto_unit_r == 4'd0) begin
                        if (crc_acc_we)  crc_acc  <= crc_acc_out;
                        if (crc_mode_we) crc_mode <= crc_mode_out;
                        if (crc_rd_we)   R[crypto_rd_r] <= crc_result;
                        crypto_active <= 1'b0;
                        cpu_state <= CPU_FETCH;
                    end
                    // SHA-2 (unit 1)
                    else if (crypto_unit_r == 4'd1) begin
                        case (crypto_op_r)
                            ISA_SHA_INIT: begin
                                // Load SHA-256 IV into ACC, set mode
                                sha_mode <= crypto_imm_r[1:0];
                                // SHA-256 IV (only mode supported in RTL)
                                legacy_acc_wen <= 4'b1111;
                                legacy_acc_wdata <= {
                                    64'h1f83d9ab_5be0cd19,
                                    64'h510e527f_9b05688c,
                                    64'h3c6ef372_a54ff53a,
                                    64'h6a09e667_bb67ae85
                                };
                                sha_msglen_lo <= 64'd0;
                                sha_msglen_hi <= 64'd0;
                                crypto_active <= 1'b0;
                                cpu_state <= CPU_FETCH;
                            end
                            ISA_SHA_ROUND: begin
                                // Begin W loading from tile memory at TSRC0
                                sha_load_cnt <= 4'd0;
                                cpu_state <= CPU_SHA_LOAD;
                            end
                            ISA_SHA_DIN: begin
                                // Feed Rs[7:0] into the block buffer: store
                                // it at TSRC0 + R0 through the data port,
                                // with a store's protection and bus faults;
                                // POST_SHA_DIN then counts the byte, advances
                                // R0 and compresses a complete block
                                // (docs/isa-reference.md, SHA-2).
                                effective_addr <= sha_tsrc0 + R[0];
                                mem_data <= {56'd0, R[crypto_rs_r][7:0]};
                                bus_size <= BUS_BYTE;
                                mem_sub <= 4'd0;
                                post_action <= POST_SHA_DIN;
                                crypto_active <= 1'b0;
                                cpu_state <= CPU_MEM_WRITE;
                            end
                            ISA_SHA_DOUT: begin
                                // Rd <- H[R[Rs] & 7].  SHA-256 packs H[2k]
                                // in ACCk's high half and H[2k+1] in its low
                                // half.
                                R[crypto_rd_r] <= {32'd0, legacy_acc_state[
                                    {R[crypto_rs_r][2:1], 6'd0} +
                                    (R[crypto_rs_r][0] ? 8'd0 : 8'd32) +: 32]};
                                crypto_active <= 1'b0;
                                cpu_state <= CPU_FETCH;
                            end
                            ISA_SHA_PAD, ISA_SHA_FINAL,
                            ISA_SHA_RELEASE: begin
                                // PAD and FINAL are handled by BIOS in software;
                                // RELEASE is an ownership-only no-op here
                                // because a full core has a private engine.
                                // (write padding manually, then SHA.ROUND)
                                // RTL treats as NOP
                                crypto_active <= 1'b0;
                                cpu_state <= CPU_FETCH;
                            end
                            default: begin
                                crypto_active <= 1'b0;
                                cpu_state <= CPU_FETCH;
                            end
                        endcase
                    end
                    // Other crypto units — NOP
                    else begin
                        crypto_active <= 1'b0;
                        cpu_state <= CPU_FETCH;
                    end
                end else if (bf_active) begin
                    R[dst_reg] <= bf_result;
                    flags[0]   <= bf_flag_z;   // Z
                    flags[2]   <= bf_flag_n;   // N
                    bf_active  <= 1'b0;
                    cpu_state  <= CPU_FETCH;
                end else begin
                    if (alu_op != ALU_CMP)
                        R[dst_reg] <= alu_result;
                    flags <= alu_flags_out;
                    cpu_state <= CPU_FETCH;
                end
                // Each crypto operation chooses its own next state: SHA.ROUND
                // goes on to load its block and SHA.DIN to store its byte.
            end

            // ============================================================
            // MEM_READ
            // ============================================================
            CPU_MEM_READ: begin
                if (mpu_fault && post_action == POST_NONE) begin
                    trap_addr <= effective_addr;
                    R[spsel]<=R[spsel]-64'd8; effective_addr<=R[spsel]-64'd8;
                    trap_return_pc<=R[psel];
                    mem_data<={55'd0,priv_level,flags};
                    flags[6]<=1'b0; priv_level<=1'b0;
                    ivec_id<={4'd0,IRQX_PRIV}; post_action<=POST_IRQ_VEC;
                    bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_WRITE;
                end else begin
                    bus_valid <= 1'b1;
                    bus_addr  <= effective_addr;
                    bus_wen   <= 1'b0;
                    if (bus_ready) begin
                        bus_valid <= 1'b0;
                        if (bus_error) begin
                            // A completed main-bus error is a synchronous
                            // fault of this exact data access.  Do not let
                            // timeout sentinel data reach architectural
                            // state, and do not consult IE or asynchronous
                            // interrupt priority before entering IRQX_BUS.
                            trap_addr <= effective_addr;
                            R[spsel] <= R[spsel] - 64'd8;
                            effective_addr <= R[spsel] - 64'd8;
                            trap_return_pc <= R[psel];
                            mem_data <= {55'd0, priv_level, flags};
                            flags[6] <= 1'b0;
                            priv_level <= 1'b0;
                            ivec_id <= IRQX_BUS;
                            post_action <= POST_IRQ_VEC;
                            bus_size <= BUS_DWORD;
                            cpu_state <= CPU_MEM_WRITE;
                        end else begin
                            case (mem_sub)
                                4'hC: R[dst_reg] <= {{56{bus_rdata[7]}}, bus_rdata[7:0]};
                                4'hD: R[dst_reg] <= {{48{bus_rdata[15]}}, bus_rdata[15:0]};
                                4'hE: R[dst_reg] <= {{32{bus_rdata[31]}}, bus_rdata[31:0]};
                                4'hF: begin
                                    R[dst_reg] <= bus_rdata;
                                    if (dst_reg == psel) fetch_pc <= bus_rdata;
                                end
                                4'h5: begin // 1802 RET
                                    T <= bus_rdata[15:0];
                                    xsel <= bus_rdata[12:8]; psel <= bus_rdata[4:0];
                                    flags[6] <= 1'b1;
                                    fetch_pc <= R[bus_rdata[4:0]];
                                    cpu_state <= CPU_FETCH;
                                end
                                4'hB: begin // DIS
                                    T <= bus_rdata[15:0];
                                    xsel <= bus_rdata[12:8]; psel <= bus_rdata[4:0];
                                    flags[6] <= 1'b0;
                                    fetch_pc <= R[bus_rdata[4:0]];
                                    cpu_state <= CPU_FETCH;
                                end
                                default: begin
                                    R[dst_reg] <= bus_rdata;
                                    if (dst_reg == psel) fetch_pc <= bus_rdata;
                                end
                            endcase

                            if (mem_sub == 4'h1) R[src_reg] <= R[src_reg] + 64'd8;
                            if (mem_sub == 4'h3) R[xsel]    <= R[xsel]    + 64'd8;

                            if (post_action == POST_RTI_POP2) begin
                                effective_addr <= R[spsel];
                                R[spsel] <= R[spsel] + 64'd8;
                                bus_size <= BUS_DWORD;
                                post_action <= POST_NONE;
                                cpu_state <= CPU_MEM_READ2;
                            end else if (mem_sub != 4'h5 && mem_sub != 4'hB) begin
                                cpu_state <= CPU_FETCH;
                            end
                        end
                    end
                end
            end

            // ============================================================
            // MEM_READ2: RTI flags pop
            // ============================================================
            CPU_MEM_READ2: begin
                bus_valid <= 1'b1;
                bus_addr  <= effective_addr;
                bus_wen   <= 1'b0;
                if (bus_ready) begin
                    bus_valid <= 1'b0;
                    if (bus_error) begin
                        trap_addr <= effective_addr;
                        ivec_id <= IRQX_BUS;
                        post_action <= POST_NONE;
                        flags[6] <= 1'b0;
                        priv_level <= 1'b0;
                        cpu_state <= CPU_HALT;
                    end else begin
                        flags <= bus_rdata[7:0];
                        priv_level <= bus_rdata[8];
                        cpu_state <= CPU_FETCH;
                    end
                end
            end

            // ============================================================
            // MEM_WRITE
            // ============================================================
            CPU_MEM_WRITE: begin
                if (mpu_fault && (post_action == POST_NONE ||
                                  post_action == POST_SHA_DIN)) begin
                    trap_addr <= effective_addr;
                    R[spsel]<=R[spsel]-64'd8; effective_addr<=R[spsel]-64'd8;
                    trap_return_pc<=R[psel];
                    mem_data<={55'd0,priv_level,flags};
                    flags[6]<=1'b0; priv_level<=1'b0;
                    ivec_id<={4'd0,IRQX_PRIV}; post_action<=POST_IRQ_VEC;
                    bus_size<=BUS_DWORD; cpu_state<=CPU_MEM_WRITE;
                end else begin
                    bus_valid <= 1'b1;
                    bus_addr  <= effective_addr;
                    bus_wdata <= mem_data;
                    bus_wen   <= 1'b1;
                    if (bus_ready) begin
                        bus_valid <= 1'b0;
                        if (bus_error) begin
                            if (post_action == POST_NONE ||
                                post_action == POST_SHA_DIN) begin
                                // The failed store has no architectural
                                // completion side effects.  Build the precise
                                // fault frame from its already-advanced PC.
                                trap_addr <= effective_addr;
                                R[spsel] <= R[spsel] - 64'd8;
                                effective_addr <= R[spsel] - 64'd8;
                                trap_return_pc <= R[psel];
                                mem_data <= {55'd0, priv_level, flags};
                                flags[6] <= 1'b0;
                                priv_level <= 1'b0;
                                ivec_id <= IRQX_BUS;
                                post_action <= POST_IRQ_VEC;
                                bus_size <= BUS_DWORD;
                                cpu_state <= CPU_MEM_WRITE;
                            end else begin
                                // The first trap-frame store itself failed.
                                // Re-entering the same unwritable stack would
                                // recurse forever, while pretending success
                                // would publish a corrupt frame.  Fail closed;
                                // CSR_BUS_ERR remains the reset-time record.
                                trap_addr <= effective_addr;
                                ivec_id <= IRQX_BUS;
                                post_action <= POST_NONE;
                                cpu_state <= CPU_HALT;
                            end
                        end else begin
                            // STXD's own store, never a trap frame after it.
                            if (mem_sub == 4'h5 && post_action == POST_NONE)
                                R[xsel] <= R[xsel] - 64'd8;
                            if (post_action == POST_IRQ_VEC) begin
                                R[spsel] <= R[spsel] - 64'd8;
                                effective_addr <= R[spsel] - 64'd8;
                                mem_data <= trap_return_pc;
                                post_action <= POST_NONE;
                                cpu_state <= CPU_IRQ_PUSH;
                            end else if (post_action == POST_SHA_DIN) begin
                                // SHA.DIN's byte is stored: count it in
                                // SHA_MSGLEN and advance R0, copying it to
                                // Rd.  When R0 + 1 reaches the 64-byte
                                // block, compress it; SHA_WAIT then writes
                                // offset 0 to R0 and Rd.
                                post_action <= POST_NONE;
                                sha_msglen_lo <= sha_msglen_lo + 64'd8;
                                if (sha_msglen_lo > 64'hFFFF_FFFF_FFFF_FFF7)
                                    sha_msglen_hi <= sha_msglen_hi + 64'd1;
                                if (R[0] >= 64'd63) begin
                                    sha_din_round <= 1'b1;
                                    sha_load_cnt  <= 4'd0;
                                    crypto_active <= 1'b1;
                                    cpu_state     <= CPU_SHA_LOAD;
                                end else begin
                                    R[0] <= R[0] + 64'd1;
                                    R[crypto_rd_r] <= R[0] + 64'd1;
                                    cpu_state <= CPU_FETCH;
                                end
                            end else
                                cpu_state <= CPU_FETCH;
                        end
                    end
                end
            end

            // ============================================================
            // IRQ_PUSH: push return PC, then load IVT vector
            // ============================================================
            CPU_IRQ_PUSH: begin
                bus_valid <= 1'b1;
                bus_addr  <= effective_addr;
                bus_wdata <= mem_data;
                bus_wen   <= 1'b1;
                bus_size  <= BUS_DWORD;
                if (bus_ready) begin
                    bus_valid <= 1'b0;
                    if (bus_error) begin
                        // No second stack location is available for a
                        // recursive fault frame.  Preserve the failing
                        // address and stop with interrupts already masked.
                        trap_addr <= effective_addr;
                        ivec_id <= IRQX_BUS;
                        post_action <= POST_NONE;
                        cpu_state <= CPU_HALT;
                    end else begin
                        effective_addr <= ivt_base +
                                          {56'd0, ivec_id, 3'b000};
                        bus_size <= BUS_DWORD;
                        cpu_state <= CPU_IRQ_LOAD;
                    end
                end
            end

            // ============================================================
            // IRQ_LOAD: read IVT vector, jump
            // ============================================================
            CPU_IRQ_LOAD: begin
                bus_valid <= 1'b1;
                bus_addr  <= effective_addr;
                bus_wen   <= 1'b0;
                bus_size  <= BUS_DWORD;
                if (bus_ready) begin
                    bus_valid <= 1'b0;
                    if (bus_error) begin
                        // A faulting vector read cannot consume the sentinel
                        // as a handler PC and cannot safely stack again.
                        trap_addr <= effective_addr;
                        ivec_id <= IRQX_BUS;
                        post_action <= POST_NONE;
                        cpu_state <= CPU_HALT;
                    end else begin
                        // A handler's first instruction never runs under
                        // a modifier the trapped instruction latched.
                        R[psel] <= bus_rdata;
                        fetch_pc <= bus_rdata;
                        ext_active <= 1'b0;
                        cpu_state <= CPU_FETCH;
                    end
                end
            end

            // ============================================================
            // IO: single-arbitration snooped memory <-> port transfer
            //   OUT: bus_wen=0, RAM M(R(X)) -> snooped to MMIO port; R(X)+=8/1
            //   INP: bus_wen=1, MMIO port -> snooped to RAM M(R(X)); R(X) kept
            // ============================================================
            CPU_IO: begin
                if (mpu_fault) begin
                    trap_addr <= effective_addr;
                    R[spsel] <= R[spsel] - 64'd8;
                    effective_addr <= R[spsel] - 64'd8;
                    trap_return_pc <= R[psel];
                    mem_data <= {55'd0, priv_level, flags};
                    flags[6] <= 1'b0;
                    priv_level <= 1'b0;
                    ivec_id <= {4'd0, IRQX_PRIV};
                    post_action <= POST_IRQ_VEC;
                    bus_size <= BUS_DWORD;
                    cpu_state <= CPU_MEM_WRITE;
                end else if (effective_addr[63:32] == MP64_MMIO_HI) begin
                    // Port I/O pairs memory with a port; R(X) in MMIO space faults.
                    trap_addr <= effective_addr;
                    R[spsel] <= R[spsel] - 64'd8;
                    effective_addr <= R[spsel] - 64'd8;
                    trap_return_pc <= R[psel];
                    mem_data <= {55'd0, priv_level, flags};
                    flags[6] <= 1'b0;
                    priv_level <= 1'b0;
                    ivec_id <= IRQX_BUS;
                    post_action <= POST_IRQ_VEC;
                    bus_size <= BUS_DWORD;
                    cpu_state <= CPU_MEM_WRITE;
                end else begin
                    bus_valid   <= 1'b1;
                    bus_addr    <= effective_addr;
                    bus_wen     <= io_is_inp;
                    bus_wdata   <= {61'd0, io_port};
                    bus_port_io <= 1'b1;
                    if (bus_ready) begin
                        bus_valid   <= 1'b0;
                        bus_port_io <= 1'b0;
                        if (!io_is_inp)
                            R[xsel] <= R[xsel] + (io_is_byte ? 64'd1 : 64'd8);
                        if (io_is_byte)
                            D <= bus_rdata[7:0];
                        cpu_state <= CPU_FETCH;
                    end
                end
            end

            // ============================================================
            // MEMALU_RD: read M(R(X)) for MEMALU
            // ============================================================
            CPU_MEMALU_RD: begin
                bus_valid <= 1'b1;
                bus_addr  <= effective_addr;
                bus_wen   <= 1'b0;
                bus_size  <= BUS_BYTE;
                if (bus_ready) begin
                    bus_valid <= 1'b0;
                    memalu_byte <= bus_rdata[7:0];
                    case (memalu_sub)
                            4'h0: D <= bus_rdata[7:0];                     // LDX
                            4'h1: begin                                    // OR.X
                                D <= bus_rdata[7:0] | D;
                                flags[0] <= ((bus_rdata[7:0] | D) == 8'd0);
                            end
                            4'h2: begin                                    // AND.X
                                D <= bus_rdata[7:0] & D;
                                flags[0] <= ((bus_rdata[7:0] & D) == 8'd0);
                            end
                            4'h3: begin                                    // XOR.X
                                D <= bus_rdata[7:0] ^ D;
                                flags[0] <= ((bus_rdata[7:0] ^ D) == 8'd0);
                            end
                            4'h4: begin                                    // ADD.X
                                {flags[1], D} <= {1'b0, bus_rdata[7:0]} + {1'b0, D};
                                flags[0] <= (({1'b0, bus_rdata[7:0]} + {1'b0, D}) == 9'd0);
                            end
                            4'h5: begin                                    // SD.X
                                {flags[1], D} <= {1'b0, bus_rdata[7:0]} - {1'b0, D};
                                flags[0] <= (({1'b0, bus_rdata[7:0]} - {1'b0, D}) == 9'd0);
                                flags[1] <= ~({1'b0, bus_rdata[7:0]} - {1'b0, D} > 9'h1FF);
                            end
                            4'h7: begin                                    // SM.X
                                {flags[1], D} <= {1'b0, D} - {1'b0, bus_rdata[7:0]};
                                flags[0] <= (({1'b0, D} - {1'b0, bus_rdata[7:0]}) == 9'd0);
                                flags[1] <= ~({1'b0, D} - {1'b0, bus_rdata[7:0]} > 9'h1FF);
                            end
                            4'h8: begin                                    // ADC.X
                                {flags[1], D} <= {1'b0, bus_rdata[7:0]} + {1'b0, D} + {8'd0, flags[1]};
                                flags[0] <= (({1'b0, bus_rdata[7:0]} + {1'b0, D} + {8'd0, flags[1]}) == 9'd0);
                            end
                            4'h9: begin                                    // SDB.X
                                {flags[1], D} <= {1'b0, bus_rdata[7:0]} - {1'b0, D} - {8'd0, ~flags[1]};
                                flags[0] <= (({1'b0, bus_rdata[7:0]} - {1'b0, D} - {8'd0, ~flags[1]}) == 9'd0);
                                flags[1] <= ~({1'b0, bus_rdata[7:0]} - {1'b0, D} - {8'd0, ~flags[1]} > 9'h1FF);
                            end
                            4'hB: begin                                    // SMB.X
                                {flags[1], D} <= {1'b0, D} - {1'b0, bus_rdata[7:0]} - {8'd0, ~flags[1]};
                                flags[0] <= (({1'b0, D} - {1'b0, bus_rdata[7:0]} - {8'd0, ~flags[1]}) == 9'd0);
                                flags[1] <= ~({1'b0, D} - {1'b0, bus_rdata[7:0]} - {8'd0, ~flags[1]} > 9'h1FF);
                            end
                            4'hF: begin D <= bus_rdata[7:0]; R[xsel] <= R[xsel]+64'd1; end // LDXA
                            default: ;
                    endcase
                    cpu_state <= CPU_FETCH;
                end
            end

            // ============================================================
            // FPU: wait for the scalar FP unit, then write back
            // ============================================================
            CPU_FPU: begin
                fpu_start_r <= 1'b0;
                if (fpu_done) begin
                    if (fpu_write) begin
                        R[dst_reg] <= fpu_result;
                    end else begin
                        // FCMP: Z, G, N, V from the comparison; C and P
                        // clear; S and I unchanged.
                        flags[0] <= fpu_cmp[0];
                        flags[5] <= fpu_cmp[1];
                        flags[2] <= fpu_cmp[2];
                        flags[3] <= fpu_cmp[3];
                        flags[1] <= 1'b0;
                        flags[4] <= 1'b0;
                    end
                    fpcsr[8:4] <= fpcsr[8:4] | fpu_flags;
                    cpu_state  <= CPU_FETCH;
                end
            end

            // ============================================================
            // MULDIV: wait for multiplier or divider, then writeback
            // ============================================================
            CPU_MULDIV: begin
                // Deassert start after one cycle
                mul_start_r <= 1'b0;

                // --- Iterative divider: 1-bit restoring, 64 cycles ---
                if (div_active) begin
                    if (div_cycle <= 7'd63) begin
                        div_remainder <= {div_remainder[62:0],
                                         div_dividend[63 - div_cycle[5:0]]};
                        if ({div_remainder[62:0],
                             div_dividend[63 - div_cycle[5:0]]} >= div_divisor)
                        begin
                            div_remainder <= {div_remainder[62:0],
                                div_dividend[63 - div_cycle[5:0]]} - div_divisor;
                            div_quotient[63 - div_cycle[5:0]] <= 1'b1;
                        end
                        div_cycle <= div_cycle + 7'd1;
                    end else begin
                        // Division complete — apply sign correction and write back
                        div_active <= 1'b0;
                        div_done_r <= 1'b1;
                        case (div_op_nib)
                            4'h4: begin // DIV (signed): Rd=quotient, R0=remainder
                                if (div_signed_op && (mul_op_a[63] ^ mul_op_b[63]))
                                    R[dst_reg] <= ~div_quotient + 64'd1;
                                else
                                    R[dst_reg] <= div_quotient;
                                if (div_signed_op && mul_op_a[63])
                                    R[0] <= ~div_remainder + 64'd1;
                                else
                                    R[0] <= div_remainder;
                            end
                            4'h5: begin // UDIV: Rd=quotient, R0=remainder
                                R[dst_reg] <= div_quotient;
                                R[0]       <= div_remainder;
                            end
                            4'h6: begin // MOD (signed): Rd=remainder
                                if (div_signed_op && mul_op_a[63])
                                    R[dst_reg] <= ~div_remainder + 64'd1;
                                else
                                    R[dst_reg] <= div_remainder;
                            end
                            4'h7: begin // UMOD: Rd=remainder
                                R[dst_reg] <= div_remainder;
                            end
                        endcase
                        flags[0] <= (div_quotient == 64'd0);
                        flags[2] <= div_quotient[63];
                        mem_sub  <= 4'd0;
                        cpu_state <= CPU_FETCH;
                    end
                end

                // --- Multiply: wait for mp64_mul done ---
                else if (mul_u_done) begin
                    mul_result <= mul_u_result;
                    if (mem_sub == 4'h1)
                        R[dst_reg] <= mul_u_result[127:64];
                    else
                        R[dst_reg] <= mul_u_result[63:0];
                    flags[0] <= (mul_u_result[63:0] == 64'd0);
                    flags[2] <= mul_u_result[63];
                    mem_sub  <= 4'd0;
                    cpu_state <= CPU_FETCH;
                end
            end

            // ============================================================
            // MEX_WAIT
            // The private engine sampled the one-cycle mex_valid dispatch in
            // DECODE. Reasserting it here could replay after the engine
            // returns to idle one edge before mex_done is observed.
            // ============================================================
            CPU_MEX_WAIT: begin
                if (mex_done) begin
                    mex_valid <= 1'b0;
                    if (mex_fault == MEX_FAULT_NONE) begin
                        // Accumulator publications update FLAGS.Z.
                        if (mex_zero_valid)
                            flags[0] <= mex_zero;
                        cpu_state <= CPU_FETCH;
                    end else begin
                        if (mex_fault == MEX_FAULT_ALIGN ||
                            mex_fault == MEX_FAULT_BUS ||
                            mex_fault == MEX_FAULT_PRIV)
                            trap_addr <= mex_fault_addr;
                        R[spsel] <= R[spsel] - 64'd8;
                        effective_addr <= R[spsel] - 64'd8;
                        trap_return_pc <= R[psel];
                        mem_data <= {55'd0, priv_level, flags};
                        flags[6] <= 1'b0;
                        priv_level <= 1'b0;
                        ivec_id <= mex_fault_vector(mex_fault);
                        post_action <= POST_IRQ_VEC;
                        bus_size <= BUS_DWORD;
                        cpu_state <= CPU_MEM_WRITE;
                    end
                end
            end

            // ============================================================
            // CSR_WAIT: acknowledged TACC control write
            // ============================================================
            CPU_CSR_WAIT: begin
                if (tacc_ctl_done) begin
                    tacc_ctl_valid <= 1'b0;
                    if (tacc_ctl_fault == MEX_FAULT_NONE) begin
                        cpu_state <= CPU_FETCH;
                    end else begin
                        R[spsel] <= R[spsel] - 64'd8;
                        effective_addr <= R[spsel] - 64'd8;
                        trap_return_pc <= R[psel];
                        mem_data <= {55'd0, priv_level, flags};
                        flags[6] <= 1'b0;
                        priv_level <= 1'b0;
                        ivec_id <= mex_fault_vector(tacc_ctl_fault);
                        post_action <= POST_IRQ_VEC;
                        bus_size <= BUS_DWORD;
                        cpu_state <= CPU_MEM_WRITE;
                    end
                end else begin
                    tacc_ctl_valid <= 1'b1;
                end
            end

            // ============================================================
            // IRQ: save FLAGS+priv first; IRQ_PUSH saves the return PC
            // ============================================================
            CPU_IRQ: begin
                R[spsel] <= R[spsel] - 64'd8;
                effective_addr <= R[spsel] - 64'd8;
                trap_return_pc <= R[psel];
                mem_data <= {55'd0, priv_level, flags};
                bus_size <= BUS_DWORD;
                flags[6] <= 1'b0;
                priv_level <= 1'b0;
                post_action <= POST_IRQ_VEC;
                cpu_state <= CPU_MEM_WRITE;
            end

            // ============================================================
            // HALT: wait for interrupt
            // ============================================================
            CPU_HALT: begin
                if (irq_pending) begin
                    idle_wait <= 1'b0;
                    ivec_id  <= {4'd0, irq_vector};
                    cpu_state <= CPU_IRQ;
                end else if (idle_wait && (irq_request || wake_due)) begin
                    // IDL ends on an enabled request whatever I is, and at
                    // WAKE_MS; with I clear it continues without vectoring.
                    idle_wait <= 1'b0;
                    cpu_state <= CPU_FETCH;
                end
            end

            // ============================================================
            // SKIP: inspect the first byte of the skipped instruction. A
            // modifier prefix, EXT.CRYPTO, EXT.FP and a MEX system operation
            // need further lookahead before the complete architectural
            // length is known; a taken SKIP passes the whole instruction,
            // its prefix included (docs/isa-reference.md, SKIP).
            // ============================================================
            CPU_SKIP: begin
                if (!icache_stall) begin
                    icache_req  <= 1'b1;
                    icache_addr <= R[psel];
                end
                if (icache_hit) begin
                    begin : skip_block
                        reg [7:0] skip_byte;
                        reg [3:0] skip_len;
                        skip_byte = select_icache_byte(icache_data,
                                                       icache_addr[2:0]);
                        if (is_modifier_prefix(skip_byte)) begin
                            skip_has_prefix <= 1'b1;
                            skip_mod    <= skip_byte[3:0];
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + 64'd1;
                            cpu_state   <= CPU_SKIP_PREFIX;
                        end else if (skip_byte == 8'hFB ||
                                     skip_byte == 8'hFC) begin
                            skip_has_prefix <= 1'b0;
                            skip_is_mex <= 1'b0;
                            skip_is_fp  <= skip_byte == 8'hFC;
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + 64'd1;
                            cpu_state   <= CPU_SKIP_CRYPTO;
                        end else if (mex_may_have_control_byte(skip_byte)) begin
                            skip_has_prefix <= 1'b0;
                            skip_is_mex <= 1'b1;
                            skip_mex_len <= instr_len(skip_byte, 1'b0, 4'd0);
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + 64'd1;
                            cpu_state   <= CPU_SKIP_CRYPTO;
                        end else begin
                            icache_req <= 1'b0;
                            skip_len = instr_len(skip_byte, 1'b0, 4'd0);
                            R[psel]  <= R[psel]
                                      + {60'd0, skip_len};
                            fetch_pc <= R[psel]
                                      + {60'd0, skip_len};
                            cpu_state <= CPU_FETCH;
                        end
                    end
                end
            end

            // A skipped prefix contributes one byte, and the body that
            // follows has the length its modifier gives it: EXT.IMM64 makes
            // LDI ten bytes, EXT.SKIP makes BR one, EXT.ETALU removes RROT's
            // control byte, and REX changes nothing. EXT.CRYPTO and EXT.FP
            // then need their second byte before their length is known.
            CPU_SKIP_PREFIX: begin
                if (!icache_stall) begin
                    icache_req  <= 1'b1;
                    icache_addr <= R[psel] + 64'd1;
                end
                if (icache_hit) begin
                    begin : skip_rex_block
                        reg [7:0] skip_byte;
                        reg [3:0] skip_len;
                        skip_byte = select_icache_byte(icache_data,
                                                       icache_addr[2:0]);
                        if (skip_byte == 8'hFB || skip_byte == 8'hFC) begin
                            skip_is_mex <= 1'b0;
                            skip_is_fp  <= skip_byte == 8'hFC;
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + 64'd2;
                            cpu_state   <= CPU_SKIP_CRYPTO;
                        end else if (mex_may_have_control_byte(skip_byte) &&
                                     skip_mod != EXT_ETALU) begin
                            skip_is_mex <= 1'b1;
                            skip_mex_len <= instr_len(skip_byte, 1'b1, skip_mod);
                            icache_req  <= 1'b1;
                            icache_addr <= R[psel] + 64'd2;
                            cpu_state   <= CPU_SKIP_CRYPTO;
                        end else begin
                            icache_req <= 1'b0;
                            skip_len = instr_len(skip_byte, 1'b1, skip_mod) + 4'd1;
                            R[psel]  <= R[psel]
                                      + {60'd0, skip_len};
                            fetch_pc <= R[psel]
                                      + {60'd0, skip_len};
                            cpu_state <= CPU_FETCH;
                        end
                    end
                end
            end

            CPU_SKIP_CRYPTO: begin
                if (!icache_stall) begin
                    icache_req <= 1'b1;
                    icache_addr <= R[psel]
                                   + (skip_has_prefix ? 64'd2 : 64'd1);
                end
                if (icache_hit) begin
                    begin : skip_crypto_block
                        reg [7:0] crypto_sub_op;
                        reg [3:0] skip_len;
                        crypto_sub_op = select_icache_byte(
                            icache_data, icache_addr[2:0]);
                        // The second byte is a MEX function byte or an
                        // EXT.CRYPTO sub-op.
                        if (skip_is_mex)
                            skip_len = (skip_has_prefix ? 4'd1 : 4'd0)
                                     + skip_mex_len
                                     + (crypto_sub_op[2:0] == 3'd7
                                        ? 4'd1 : 4'd0);
                        else if (skip_is_fp)
                            skip_len = (skip_has_prefix ? 4'd1 : 4'd0)
                                     + (fp_has_t(crypto_sub_op)
                                        ? 4'd4 : 4'd3);
                        else
                            skip_len = (skip_has_prefix ? 4'd1 : 4'd0)
                                     + (crypto_is_bare(crypto_sub_op)
                                        ? 4'd2 : 4'd3);
                        icache_req <= 1'b0;
                        R[psel]  <= R[psel] + {60'd0, skip_len};
                        fetch_pc <= R[psel] + {60'd0, skip_len};
                        cpu_state <= CPU_FETCH;
                    end
                end
            end

            // ============================================================
            // BIST: memory self-test via bus
            // ============================================================
            CPU_BIST: begin
                begin : bist_block
                    reg [63:0] bist_wdata;
                    reg [63:0] bist_expect;
                    reg [63:0] bist_byte_addr;

                    bist_byte_addr = {41'd0, bist_addr_cnt, 3'b000} + 64'h1000;

                    case (bist_pattern)
                        2'd1: bist_wdata = (bist_phase <= 3'd1) ? 64'd0 : 64'hFFFF_FFFF_FFFF_FFFF;
                        2'd2: bist_wdata = (bist_phase <= 3'd1) ? 64'hAAAA_AAAA_AAAA_AAAA : 64'h5555_5555_5555_5555;
                        2'd3: bist_wdata = bist_byte_addr;
                        default: bist_wdata = 64'd0;
                    endcase
                    bist_expect = bist_wdata;

                    case (bist_phase)
                        3'd0, 3'd2: begin
                            bus_valid <= 1'b1; bus_addr <= bist_byte_addr;
                            bus_wen <= 1'b1; bus_wdata <= bist_wdata;
                            bus_size <= BUS_DWORD;
                            if (bus_ready) begin
                                bus_valid <= 1'b0;
                                if (bist_addr_cnt == 20'd255) begin
                                    bist_addr_cnt <= 20'd0; bist_phase <= bist_phase + 3'd1;
                                end else
                                    bist_addr_cnt <= bist_addr_cnt + 20'd1;
                            end
                        end
                        3'd1, 3'd3: begin
                            bus_valid <= 1'b1; bus_addr <= bist_byte_addr;
                            bus_wen <= 1'b0; bus_size <= BUS_DWORD;
                            if (bus_ready) begin
                                bus_valid <= 1'b0;
                                if (bus_rdata != bist_expect) begin
                                    bist_status <= 2'd3; bist_fail_addr <= bist_byte_addr;
                                    bist_fail_data <= bus_rdata;
                                    bist_running <= 1'b0; cpu_state <= CPU_FETCH;
                                end else if (bist_addr_cnt == 20'd255) begin
                                    bist_addr_cnt <= 20'd0;
                                    if ((bist_pattern == 2'd3 && bist_phase == 3'd1)
                                        || bist_phase == 3'd3) begin
                                        bist_status <= 2'd2; bist_running <= 1'b0;
                                        cpu_state <= CPU_FETCH;
                                    end else
                                        bist_phase <= bist_phase + 3'd1;
                                end else
                                    bist_addr_cnt <= bist_addr_cnt + 20'd1;
                            end
                        end
                        default: begin
                            bist_status <= 2'd2; bist_running <= 1'b0; cpu_state <= CPU_FETCH;
                        end
                    endcase
                end
            end

            // ============================================================
            // STRING: EXT.STRING engine stall — forward bus, await done
            // ============================================================
            CPU_STRING: begin
                string_start_r <= 1'b0;
                // Forward string engine bus to CPU bus outputs
                bus_valid <= str_bus_req;
                bus_addr  <= str_bus_addr;
                bus_wdata <= str_bus_wdata;
                bus_wen   <= str_bus_wr;
                bus_size  <= BUS_BYTE;

                if (str_done) begin
                    // Writeback: Rd
                    R[string_dst_reg] <= str_out_dst;
                    // Writeback: Rs (depends on sub-op)
                    if (string_op_r == 4'h02)        // BFILL: Rs was count
                        R[string_src_reg] <= str_out_len;
                    else if (string_op_r == 4'h04)   // BSRCH: Rs ← offset
                        R[string_src_reg] <= str_out_result;
                    else                              // CMOVE/CMOVE>/BCOMP
                        R[string_src_reg] <= str_out_src;
                    // Writeback: R0 (length) for non-BFILL ops
                    if (string_op_r != 4'h02)
                        R[0] <= str_out_len;
                    // Flags: update Z/G for BCOMP and BSRCH
                    if (string_op_r == 4'h03 || string_op_r == 4'h04) begin
                        flags[0] <= str_flag_z;  // Z
                        flags[5] <= str_flag_g;  // G
                    end
                    cpu_state <= CPU_FETCH;
                end
            end

            // ============================================================
            // SHA_LOAD: Read 8 × 64-bit words from tile mem into sha_w_buf
            // ============================================================
            CPU_SHA_LOAD: begin
                // One read in flight at a time: a ready seen before this
                // state issued its read belongs to an earlier access.
                if (!sha_rd_pending) begin
                    bus_valid <= 1'b1;
                    bus_addr  <= sha_tsrc0 + {sha_load_cnt[2:0], 3'b000};
                    bus_wen   <= 1'b0;
                    bus_size  <= BUS_DWORD;
                    sha_rd_pending <= 1'b1;
                end else if (bus_ready) begin
                    bus_valid <= 1'b0;
                    sha_rd_pending <= 1'b0;
                    // SHA-2 reads its words big-endian from little-endian
                    // memory: the qword's bytes 0-3 are W[2i], 4-7 W[2i+1].
                    sha_w_buf[{sha_load_cnt[2:0], 1'b0}] <=
                        {bus_rdata[7:0], bus_rdata[15:8],
                         bus_rdata[23:16], bus_rdata[31:24]};
                    sha_w_buf[{sha_load_cnt[2:0], 1'b0} | 4'd1] <=
                        {bus_rdata[39:32], bus_rdata[47:40],
                         bus_rdata[55:48], bus_rdata[63:56]};
                    if (sha_load_cnt[2:0] == 3'd7) begin
                        // All 16 W words loaded — start compression
                        sha_start_r <= 1'b1;
                        cpu_state   <= CPU_SHA_WAIT;
                    end else begin
                        sha_load_cnt <= sha_load_cnt + 4'd1;
                    end
                end
            end

            // ============================================================
            // SHA_WAIT: Wait for 64-round compression engine to finish
            // ============================================================
            CPU_SHA_WAIT: begin
                if (sha_done) begin
                    // Write back H' to ACC registers
                    legacy_acc_wen <= 4'b1111;
                    legacy_acc_wdata <= {
                        sha_h_out_flat[6*32 +: 32],
                        sha_h_out_flat[7*32 +: 32],
                        sha_h_out_flat[4*32 +: 32],
                        sha_h_out_flat[5*32 +: 32],
                        sha_h_out_flat[2*32 +: 32],
                        sha_h_out_flat[3*32 +: 32],
                        sha_h_out_flat[0*32 +: 32],
                        sha_h_out_flat[1*32 +: 32]
                    };
                    // A compression sets Z and leaves SHA_MSGLEN, which
                    // counts SHA.DIN's bytes and CSR writes alone.  One
                    // that completes a SHA.DIN restarts the block: R0 and
                    // Rd become 0.
                    flags[0] <= 1'b1;
                    if (sha_din_round) begin
                        R[0] <= 64'd0;
                        R[crypto_rd_r] <= 64'd0;
                        sha_din_round <= 1'b0;
                    end
                    crypto_active <= 1'b0;
                    cpu_state <= CPU_FETCH;
                end
            end

            // ============================================================
            // DICT: EXT.DICT engine stall — forward bus, await done
            // ============================================================
            CPU_DICT: begin
                dict_start_r <= 1'b0;
                // Forward dict engine bus to CPU bus outputs
                bus_valid <= dict_bus_req;
                bus_addr  <= dict_bus_addr;
                bus_wdata <= dict_bus_wdata;
                bus_wen   <= dict_bus_wr;
                bus_size  <= BUS_BYTE;

                if (dict_done) begin
                    // Writeback: Rd ← XT result for DFIND
                    if (dict_op_r == 4'h00)
                        R[dict_dst_reg] <= dict_xt_out;
                    // Flags
                    flags[0] <= dict_flag_z;  // Z = found / success
                    flags[3] <= dict_flag_v;  // V = overflow (DINS)
                    cpu_state <= CPU_FETCH;
                end
            end

            endcase
            end

            // Every completed write on this core's data port invalidates the
            // exact writer-local byte span.  This central point includes
            // scalar stores, both interrupt stack writes, BIST, and the
            // EXT.STRING engine, and it remains active while lookup is
            // disabled.
            if (bus_valid && bus_wen && bus_ready && !bus_error) begin
                icache_inv_line <= 1'b1;
                icache_inv_addr <= bus_addr;
                case (bus_size)
                    BUS_BYTE:  icache_inv_size <= 7'd1;
                    BUS_HALF:  icache_inv_size <= 7'd2;
                    BUS_WORD:  icache_inv_size <= 7'd4;
                    default:   icache_inv_size <= 7'd8;
                endcase
            end
        end
    end

endmodule
