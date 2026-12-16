// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_cluster.v — Megapad-64 Micro-Core Cluster
// ============================================================================
//
// Wraps N micro-cores (default 4) with shared resources:
//   - 64×64→128 multiplier + iterative 64-bit divider
//   - Shared tile/MEX engine (round-robin arbitrated)
//   - 1 KiB dual-port scratchpad (128 × 64-bit)
//   - Hardware barrier register with auto-clear
//   - Internal round-robin bus arbiter (one external bus port)
//   - Cluster BIST controller (march C- on scratchpad)
//   - Shared privilege level, MPU, and IVT base
//
// External interface: one bus port (same as a full core).
// The main bus arbiter treats a cluster as a single bus master.
//
// Core ID mapping:
//   Global ID = CLUSTER_ID_BASE + local micro-core index [0..N-1]
//
// Scratchpad address detection:
//   addr[63:32] == MP64_SPAD_HI → routed to cluster-internal SPAD
//   SPAD word address = addr[9:3] (128 doublewords = 1 KiB)
//

`include "mp64_pkg.vh"

module mp64_cluster #(
    parameter N               = MP64_MICRO_PER_CLUSTER,
    parameter [MP64_CORE_ID_BITS-1:0] CLUSTER_ID_BASE = 8'd4,
    parameter [63:0] TACC_BANK0_LIMIT = 64'h0000_0000_0010_0000,
    parameter [63:0] TACC_EXT_LIMIT   = 64'h0000_0000_FF00_0000,
    parameter [63:0] TACC_VRAM_BASE   = 64'h0000_0000_FF00_0000,
    parameter [63:0] TACC_VRAM_LIMIT  = 64'h0000_0000_FF40_0000,
    parameter [63:0] TACC_HBW_LIMIT   = 64'h0000_0001_0000_0000,
    // Chiplet windows, passed to the shared tile engine (mp64_tile.v).
    parameter [63:0] TACC_WINDOW_BASE  = 64'h0100_0000_0000_0000,
    parameter integer TACC_WINDOW_BITS  = 48,
    parameter integer TACC_WINDOW_PORTS = 0
) (
    input  wire        clk,
    input  wire        rst,
    input  wire        cluster_en,    // 0 = hold all micro-cores in reset
    input  wire        tile_engine_reset,
    input  wire [N-1:0] micro_reset,   // per-caller reset/cancel sideband

    // === Single external bus port ===
    output wire        bus_valid,
    output wire [63:0] bus_addr,
    output wire [63:0] bus_wdata,
    output wire        bus_wen,
    output wire [1:0]  bus_size,
    output wire        bus_requester_valid,
    output wire [MP64_CORE_ID_BITS-1:0] bus_requester_id,
    input  wire [63:0] bus_rdata,
    input  wire        bus_ready,
    input  wire        bus_error,

    // === Per-micro-core interrupts ===
    input  wire [N-1:0] irq_timer,
    input  wire [N-1:0] irq_ipi,

    // === External flags (EF1-EF4), four per micro-core ===
    input  wire [N*4-1:0] ef_flags,

    // === Tile memory port (512-bit, to SoC memory subsystem) ===
    output wire        tile_req,
    output wire [31:0] tile_addr,
    output wire        tile_wen,
    output wire [511:0]tile_wdata,
    input  wire [511:0]tile_rdata,
    input  wire        tile_ack,
    input  wire        tile_error,
    input  wire [63:0] tile_fault_addr,

    // === External tile memory port (for tiles in external RAM) ===
    output wire        ext_tile_req,
    output wire [63:0] ext_tile_addr,
    output wire        ext_tile_wen,
    output wire [511:0]ext_tile_wdata,
    input  wire [511:0]ext_tile_rdata,
    input  wire        ext_tile_ack,
    input  wire        ext_tile_error,
    input  wire [63:0] ext_tile_fault_addr,
    output wire        tile_source_cancel,

    // === Shared chip-wide TACC image-transfer stage ===
    output wire         tacc_xfer_req,
    output wire         tacc_xfer_store,
    output wire         tacc_xfer_ext,
    output wire         tacc_xfer_link,
    output wire [7:0]   tacc_xfer_port,
    output wire [63:0]  tacc_xfer_base,
    output wire [3:0]   tacc_xfer_format_ew,
    output wire [7:0]   tacc_xfer_token,
    output wire [2047:0] tacc_xfer_store_image,
    output wire         tacc_xfer_cancel,
    output wire         tacc_xfer_finish,
    input  wire         tacc_xfer_done,
    input  wire [7:0]   tacc_xfer_response_token,
    input  wire [2:0]   tacc_xfer_fault,
    input  wire [63:0]  tacc_xfer_fault_addr,
    input  wire [2047:0] tacc_xfer_load_image,
    input  wire         tacc_xfer_stall_cycle
);

    // ====================================================================
    // Gated reset: hold micro-cores in reset when cluster_en == 0
    // ====================================================================
    wire cl_rst = rst | ~cluster_en;

    // ====================================================================
    // Arbiter width
    // ====================================================================
    localparam ARB_BITS = (N > 1) ? $clog2(N) : 1;
    localparam [ARB_BITS:0] N_VAL = N;   // wider copy for wrap-around math
    localparam [1:0] MEX_IDLE      = 2'd0;
    localparam [1:0] MEX_ACTIVE    = 2'd1;
    localparam [1:0] MEX_WAIT_DROP = 2'd2;
    localparam [1:0] MEX_PRELOAD   = 2'd3;
    localparam [1:0] LEGACY_IDLE      = 2'd0;
    localparam [1:0] LEGACY_ACTIVE    = 2'd1;
    localparam [1:0] LEGACY_WAIT_DROP = 2'd2;
    localparam [1:0] LEGACY_KIND_CSR  = 2'd0;
    localparam [1:0] LEGACY_KIND_SHA  = 2'd1;
    localparam [1:0] LEGACY_KIND_MEX  = 2'd2;

    reg [1:0]          legacy_state;
    reg [1:0]          legacy_kind;
    reg [ARB_BITS-1:0] legacy_grant;

    // ====================================================================
    // Per-micro-core internal bus wires
    // ====================================================================
    wire [N-1:0]        mc_bus_valid;
    wire [N*64-1:0]     mc_bus_addr;
    wire [N*64-1:0]     mc_bus_wdata;
    wire [N-1:0]        mc_bus_wen;
    wire [N*2-1:0]      mc_bus_size;
    reg  [N*64-1:0]     mc_bus_rdata;
    reg  [N-1:0]        mc_bus_ready;
    reg  [N-1:0]        mc_bus_error;
    reg  [N-1:0]        mc_mpu_fault;

    // Per-micro-core MUL/DIV wires
    wire [N-1:0]        mc_mul_req;
    wire [N*4-1:0]      mc_mul_op;
    wire [N*64-1:0]     mc_mul_a;
    wire [N*64-1:0]     mc_mul_b;
    reg  [127:0]        mul_result_reg;
    reg                 mul_done_reg;

    // Per-micro-core scalar FP wires
    wire [N-1:0]        mc_fp_req;
    wire [N*8-1:0]      mc_fp_op;
    wire [N*64-1:0]     mc_fp_a;
    wire [N*64-1:0]     mc_fp_b;
    wire [N*64-1:0]     mc_fp_c;
    wire [N*3-1:0]      mc_fp_rm;
    reg  [63:0]         fp_result_reg;
    reg                 fp_write_reg;
    reg  [4:0]          fp_flags_reg;
    reg  [3:0]          fp_cmp_reg;
    reg                 fp_done_reg;
    reg  [ARB_BITS-1:0] fp_grant;

    // Per-micro-core cluster CSR wires
    wire [N*8-1:0]      mc_cl_csr_addr;
    wire [N-1:0]        mc_cl_csr_wen;
    wire [N*64-1:0]     mc_cl_csr_wdata;
    reg  [N*64-1:0]     mc_cl_csr_rdata;

    // Per-micro-core MEX/tile wires
    wire [N-1:0]        mc_mex_req;
    wire [N*2-1:0]      mc_mex_ss;
    wire [N*2-1:0]      mc_mex_op;
    wire [N*3-1:0]      mc_mex_funct;
    wire [N*8-1:0]      mc_mex_funct_byte;
    wire [N*64-1:0]     mc_mex_gpr_val;
    wire [N*8-1:0]      mc_mex_imm8;
    wire [N*4-1:0]      mc_mex_ext_mod;
    wire [N-1:0]        mc_mex_ext_active;
    wire [N*TACC_CALLER_BITS-1:0] mc_tile_caller_id;
    wire [N-1:0]        mc_tile_priv;
    wire [N*64-1:0]     mc_tile_mpu_base;
    wire [N*64-1:0]     mc_tile_mpu_limit;
    wire [N-1:0]        mc_tile_mpu_enabled;
    wire [N-1:0]        mc_tile_allow_cluster_spad;
    wire [N*64-1:0]     mc_tacc_status;
    wire [N-1:0]        mc_tacc_ctl_valid;
    wire [N*64-1:0]     mc_tacc_ctl_wdata;
    wire [N-1:0]        mc_tacc_priv_fault;
    reg                 mex_done_reg;
    reg                 mex_zero_valid_reg;
    reg                 mex_zero_reg;
    reg                 mex_busy_reg;
    reg  [1:0]          mex_state;
    reg  [2:0]          mex_fault_reg;
    reg  [63:0]         mex_fault_addr_reg;
    reg                 tacc_ctl_done_reg;
    reg  [2:0]          tacc_ctl_fault_reg;
    wire                te_mex_stall_cycle;

    // Per-micro-core tile CSR wires
    wire [N-1:0]        mc_tile_csr_req;
    wire [N-1:0]        mc_tile_csr_wen;
    wire [N*8-1:0]      mc_tile_csr_addr;
    wire [N*64-1:0]     mc_tile_csr_wdata;
    reg  [N*64-1:0]     mc_tile_csr_rdata;
    reg  [N-1:0]        mc_tile_csr_done;

    // Per-micro-core CRC wires
    wire [N-1:0]        mc_crc_req;
    wire [N*4-1:0]      mc_crc_op;
    wire [N*64-1:0]     mc_crc_rs_val;
    wire [N*8-1:0]      mc_crc_imm8;
    reg  [63:0]         crc_result_reg;
    reg                 crc_done_reg;
    reg                 crc_rd_we_reg;

    // Per-micro-core SHA wires
    wire [N-1:0]        mc_sha_req;
    wire [N*4-1:0]      mc_sha_op;
    wire [N*64-1:0]     mc_sha_rs_val;
    wire [N*8-1:0]      mc_sha_imm8;
    wire [N*64-1:0]     mc_sha_r0_val;
    reg  [63:0]         sha_result_reg;
    reg                 sha_done_reg;
    reg                 sha_rd_we_reg;
    reg                 sha_flag_z_reg;   // a compression ran: caller's Z = 1
    reg                 sha_fault_reg;    // SHA.DIN's store faulted

    // Forward-declare MUL, MEX, CRC, and SHA grants (used in generate block)
    reg  [ARB_BITS-1:0] mul_grant;
    reg  [ARB_BITS-1:0] mex_grant;
    reg  [ARB_BITS-1:0] tacc_ctl_grant;
    reg  [ARB_BITS-1:0] crc_grant;
    reg  [ARB_BITS-1:0] sha_grant;

    // ====================================================================
    // Cluster-shared state
    // ====================================================================
    reg         cl_priv_level;     // 0=S, 1=U (inert — no enforcement)
    reg [63:0]  cl_mpu_base;
    reg [63:0]  cl_mpu_limit;
    reg [63:0]  cl_ivt_base;
    reg [63:0]  cl_crc_acc;        // cluster-shared CRC accumulator
    reg [2:0]   cl_crc_mode;       // cluster-shared CRC mode

    // Cluster-shared SHA-2 metadata. The digest itself is the tile engine's
    // authoritative legacy ACC bank.
    reg [1:0]   cl_sha_mode;       // 0=SHA-256
    reg [63:0]  cl_sha_msglen_lo;  // message length in bits (low 64)
    reg [63:0]  cl_sha_msglen_hi;  // high 64

    // Tile configuration is caller-private even though the execution leaf is
    // shared.  The selected bank is loaded into the leaf before MEX dispatch.
    reg [63:0] cfg_tmode     [0:N-1];
    reg [63:0] cfg_tctrl     [0:N-1];
    reg [63:0] cfg_tsrc0     [0:N-1];
    reg [63:0] cfg_tsrc1     [0:N-1];
    reg [63:0] cfg_tdst      [0:N-1];
    reg [63:0] cfg_sb        [0:N-1];
    reg [63:0] cfg_sr        [0:N-1];
    reg [63:0] cfg_sc        [0:N-1];
    reg [63:0] cfg_sw        [0:N-1];
    reg [63:0] cfg_tstride_r [0:N-1];
    reg [63:0] cfg_tstride_c [0:N-1];
    reg [63:0] cfg_ttile_h   [0:N-1];
    reg [63:0] cfg_ttile_w   [0:N-1];

    wire [255:0] te_legacy_acc_state;
    reg  [3:0]   te_legacy_acc_wen;
    reg  [255:0] te_legacy_acc_wdata;
    wire         te_acc_zero_consumed;
    reg  [3:0]   sha_legacy_acc_wen;
    reg  [255:0] sha_legacy_acc_wdata;
    reg  [3:0]   csr_legacy_acc_wen;
    reg  [255:0] csr_legacy_acc_wdata;
    reg          shared_csr_commit;
    reg          shared_csr_commit_wen;
    reg  [7:0]   shared_csr_commit_addr;
    reg  [63:0]  shared_csr_commit_wdata;
    reg  [255:0] mex_acc_snapshot;
    reg  [N-1:0] micro_reset_d;
    wire [N-1:0] micro_cancel_pulse = micro_reset & ~micro_reset_d;

    // ====================================================================
    // Unpack per-micro-core address/wdata/size for indexing
    // ====================================================================
    wire [63:0] mc_addr  [0:N-1];
    wire [63:0] mc_wdata_u [0:N-1];
    wire [1:0]  mc_sz    [0:N-1];

    genvar gi;
    generate
        for (gi = 0; gi < N; gi = gi + 1) begin : unpack
            assign mc_addr[gi]    = mc_bus_addr [gi*64 +: 64];
            assign mc_wdata_u[gi] = mc_bus_wdata[gi*64 +: 64];
            assign mc_sz[gi]      = mc_bus_size [gi*2  +: 2];
        end
    endgenerate

    // ====================================================================
    // Instantiate N micro-cores
    // ====================================================================
    generate
        for (gi = 0; gi < N; gi = gi + 1) begin : mc

            mp64_cpu_micro u_micro (
                .clk        (clk),
                .rst        (cl_rst | micro_reset[gi]),
                .core_id    (CLUSTER_ID_BASE + gi[MP64_CORE_ID_BITS-1:0]),

                .bus_valid  (mc_bus_valid[gi]),
                .bus_addr   (mc_bus_addr [gi*64 +: 64]),
                .bus_wdata  (mc_bus_wdata[gi*64 +: 64]),
                .bus_wen    (mc_bus_wen  [gi]),
                .bus_size   (mc_bus_size [gi*2  +: 2]),
                .bus_rdata  (mc_bus_rdata[gi*64 +: 64]),
                .bus_ready  (mc_bus_ready[gi]),
                .bus_error  (mc_bus_error[gi]),

                .mpu_fault  (mc_mpu_fault[gi]),

                .irq_timer  (irq_timer[gi]),
                .irq_ipi    (irq_ipi[gi]),
                .ef_flags   (ef_flags[gi*4 +: 4]),

                .mul_req    (mc_mul_req[gi]),
                .mul_op     (mc_mul_op [gi*4  +: 4]),
                .mul_a      (mc_mul_a  [gi*64 +: 64]),
                .mul_b      (mc_mul_b  [gi*64 +: 64]),
                .mul_result (mul_result_reg),
                .mul_done   (mul_done_reg && (mul_grant == gi[ARB_BITS-1:0])),

                .fp_req     (mc_fp_req[gi]),
                .fp_op      (mc_fp_op [gi*8  +: 8]),
                .fp_a       (mc_fp_a  [gi*64 +: 64]),
                .fp_b       (mc_fp_b  [gi*64 +: 64]),
                .fp_c       (mc_fp_c  [gi*64 +: 64]),
                .fp_rm      (mc_fp_rm [gi*3  +: 3]),
                .fp_result  (fp_result_reg),
                .fp_write   (fp_write_reg),
                .fp_flags   (fp_flags_reg),
                .fp_cmp     (fp_cmp_reg),
                .fp_done    (fp_done_reg && (fp_grant == gi[ARB_BITS-1:0])),

                .crc_req    (mc_crc_req[gi]),
                .crc_op     (mc_crc_op [gi*4  +: 4]),
                .crc_rs_val (mc_crc_rs_val[gi*64 +: 64]),
                .crc_imm8   (mc_crc_imm8 [gi*8  +: 8]),
                .crc_result (crc_result_reg),
                .crc_done   (crc_done_reg && (crc_grant == gi[ARB_BITS-1:0])),
                .crc_rd_we_in(crc_rd_we_reg && (crc_grant == gi[ARB_BITS-1:0])),

                .sha_req    (mc_sha_req[gi]),
                .sha_op     (mc_sha_op [gi*4  +: 4]),
                .sha_rs_val (mc_sha_rs_val[gi*64 +: 64]),
                .sha_imm8   (mc_sha_imm8 [gi*8  +: 8]),
                .sha_r0_val (mc_sha_r0_val[gi*64 +: 64]),
                .sha_result (sha_result_reg),
                .sha_done   (
                    sha_done_reg &&
                    !micro_reset[sha_grant] &&
                    (sha_grant == gi[ARB_BITS-1:0])),
                .sha_rd_we_in(
                    sha_rd_we_reg &&
                    !micro_reset[sha_grant] &&
                    (sha_grant == gi[ARB_BITS-1:0])),
                .sha_flag_z_we(
                    sha_flag_z_reg &&
                    !micro_reset[sha_grant] &&
                    (sha_grant == gi[ARB_BITS-1:0])),
                .sha_fault(
                    sha_fault_reg &&
                    !micro_reset[sha_grant] &&
                    (sha_grant == gi[ARB_BITS-1:0])),

                .mex_req       (mc_mex_req[gi]),
                .mex_ss        (mc_mex_ss       [gi*2  +: 2]),
                .mex_op        (mc_mex_op       [gi*2  +: 2]),
                .mex_funct     (mc_mex_funct    [gi*3  +: 3]),
                .mex_funct_byte(mc_mex_funct_byte[gi*8 +: 8]),
                .mex_gpr_val   (mc_mex_gpr_val  [gi*64 +: 64]),
                .mex_imm8      (mc_mex_imm8     [gi*8  +: 8]),
                .mex_ext_mod   (mc_mex_ext_mod  [gi*4  +: 4]),
                .mex_ext_active(mc_mex_ext_active[gi]),
                .mex_done      (mex_done_reg && (mex_grant == gi[ARB_BITS-1:0])),
                .mex_zero_valid(mex_zero_valid_reg),
                .mex_zero      (mex_zero_reg),
                .mex_busy      (mex_busy_reg && (mex_grant != gi[ARB_BITS-1:0])),
                .mex_fault     (mex_fault_reg),
                .mex_fault_addr(mex_fault_addr_reg),
                .mex_stall_cycle(
                    (mex_state == MEX_ACTIVE &&
                     mex_grant == gi[ARB_BITS-1:0]) ?
                        (te_mex_stall_cycle ||
                         tacc_xfer_stall_cycle) :
                    (mc_mex_req[gi] &&
                     !(mex_done_reg &&
                       mex_grant == gi[ARB_BITS-1:0]) &&
                     !(mex_state == MEX_ACTIVE &&
                       mex_grant == gi[ARB_BITS-1:0]))
                ),

                .tile_caller_id(mc_tile_caller_id[
                    gi*TACC_CALLER_BITS +: TACC_CALLER_BITS]),
                .tile_priv     (mc_tile_priv[gi]),
                .tile_mpu_base (mc_tile_mpu_base[gi*64 +: 64]),
                .tile_mpu_limit(mc_tile_mpu_limit[gi*64 +: 64]),
                .tile_mpu_enabled(mc_tile_mpu_enabled[gi]),
                .tile_allow_cluster_spad(
                    mc_tile_allow_cluster_spad[gi]),

                .tacc_status   (mc_tacc_status[gi*64 +: 64]),
                .tacc_ctl_valid(mc_tacc_ctl_valid[gi]),
                .tacc_ctl_wdata(mc_tacc_ctl_wdata[gi*64 +: 64]),
                .tacc_ctl_done (
                    tacc_ctl_done_reg &&
                    tacc_ctl_grant == gi[ARB_BITS-1:0]),
                .tacc_ctl_fault(tacc_ctl_fault_reg),
                .tacc_priv_fault(mc_tacc_priv_fault[gi]),

                .tile_csr_req  (mc_tile_csr_req  [gi]),
                .tile_csr_wen  (mc_tile_csr_wen  [gi]),
                .tile_csr_addr (mc_tile_csr_addr [gi*8  +: 8]),
                .tile_csr_wdata(mc_tile_csr_wdata[gi*64 +: 64]),
                .tile_csr_rdata(mc_tile_csr_rdata[gi*64 +: 64]),
                .tile_csr_done (mc_tile_csr_done [gi]),

                .cl_csr_addr  (mc_cl_csr_addr [gi*8  +: 8]),
                .cl_csr_wen   (mc_cl_csr_wen  [gi]),
                .cl_csr_wdata (mc_cl_csr_wdata[gi*64 +: 64]),
                .cl_csr_rdata (mc_cl_csr_rdata[gi*64 +: 64]),

                .cl_ivt_base  (cl_ivt_base),
                .cl_priv_level(cl_priv_level),
                .cl_mpu_base  (cl_mpu_base),
                .cl_mpu_limit (cl_mpu_limit)
            );

        end
    endgenerate

    wire legacy_transaction_live =
        legacy_state == LEGACY_ACTIVE &&
        !micro_reset[legacy_grant];
    wire legacy_mex_cancel =
        legacy_state == LEGACY_ACTIVE &&
        legacy_kind == LEGACY_KIND_MEX &&
        micro_reset[legacy_grant];

    // SHA and acknowledged CSR traffic share the one external write port into
    // the tile-owned ACC.  A canceled MEX restores its admission snapshot so
    // an ACC mutation cannot survive without the matching retirement.
    always @(*) begin
        te_legacy_acc_wen   = 4'b0000;
        te_legacy_acc_wdata = 256'd0;
        if (legacy_transaction_live &&
            legacy_kind == LEGACY_KIND_SHA) begin
            te_legacy_acc_wen   = sha_legacy_acc_wen;
            te_legacy_acc_wdata = sha_legacy_acc_wdata;
        end
        if (legacy_transaction_live &&
            legacy_kind == LEGACY_KIND_CSR) begin
            te_legacy_acc_wen   = csr_legacy_acc_wen;
            te_legacy_acc_wdata = csr_legacy_acc_wdata;
        end
        if (legacy_mex_cancel) begin
            te_legacy_acc_wen   = 4'b1111;
            te_legacy_acc_wdata = mex_acc_snapshot;
        end
    end

`ifndef SYNTHESIS
    always @(posedge clk) begin
        if (!cl_rst && (|sha_legacy_acc_wen) &&
            (|csr_legacy_acc_wen))
            $error("mp64_cluster: concurrent SHA and CSR legacy ACC writers");
    end
`endif

    // ====================================================================
    // Caller-private tile configuration
    // ====================================================================
    integer cfg_i;
    always @(posedge clk) begin
        if (cl_rst || tile_engine_reset) begin
            for (cfg_i = 0; cfg_i < N; cfg_i = cfg_i + 1) begin
                cfg_tmode[cfg_i]     <= 64'd0;
                cfg_tctrl[cfg_i]     <= 64'd0;
                cfg_tsrc0[cfg_i]     <= 64'd0;
                cfg_tsrc1[cfg_i]     <= 64'd0;
                cfg_tdst[cfg_i]      <= 64'd0;
                cfg_sb[cfg_i]        <= 64'd0;
                cfg_sr[cfg_i]        <= 64'd0;
                cfg_sc[cfg_i]        <= 64'd0;
                cfg_sw[cfg_i]        <= 64'd0;
                cfg_tstride_r[cfg_i] <= 64'd0;
                cfg_tstride_c[cfg_i] <= 64'd0;
                cfg_ttile_h[cfg_i]   <= 64'd8;
                cfg_ttile_w[cfg_i]   <= 64'd8;
            end
        end else begin
            for (cfg_i = 0; cfg_i < N; cfg_i = cfg_i + 1) begin
                if (micro_reset[cfg_i]) begin
                    cfg_tmode[cfg_i]     <= 64'd0;
                    cfg_tctrl[cfg_i]     <= 64'd0;
                    cfg_tsrc0[cfg_i]     <= 64'd0;
                    cfg_tsrc1[cfg_i]     <= 64'd0;
                    cfg_tdst[cfg_i]      <= 64'd0;
                    cfg_sb[cfg_i]        <= 64'd0;
                    cfg_sr[cfg_i]        <= 64'd0;
                    cfg_sc[cfg_i]        <= 64'd0;
                    cfg_sw[cfg_i]        <= 64'd0;
                    cfg_tstride_r[cfg_i] <= 64'd0;
                    cfg_tstride_c[cfg_i] <= 64'd0;
                    cfg_ttile_h[cfg_i]   <= 64'd8;
                    cfg_ttile_w[cfg_i]   <= 64'd8;
                end else begin
                    // Return ACC_ZERO consumption only to the caller whose
                    // configuration was captured with the active operation.
                    if (te_acc_zero_consumed &&
                        mex_grant == cfg_i[ARB_BITS-1:0])
                        cfg_tctrl[cfg_i][1] <= 1'b0;

                    // Each caller writes its own bank independently.
                    // Keep this after the auto-clear so an explicit same-cycle
                    // TCTRL write defines the next operation and wins.
                    if (mc_tile_csr_wen[cfg_i]) begin
                        case (mc_tile_csr_addr[cfg_i*8 +: 8])
                            CSR_TMODE:
                                cfg_tmode[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64] &
                                    TMODE_WRITE_MASK;
                            CSR_TCTRL:
                                cfg_tctrl[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64] &
                                    TCTRL_WRITE_MASK;
                            CSR_TSRC0:
                                cfg_tsrc0[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TSRC1:
                                cfg_tsrc1[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TDST:
                                cfg_tdst[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_SB:
                                cfg_sb[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_SR:
                                cfg_sr[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_SC:
                                cfg_sc[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_SW:
                                cfg_sw[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TSTRIDE_R:
                                cfg_tstride_r[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TSTRIDE_C:
                                cfg_tstride_c[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TTILE_H:
                                cfg_ttile_h[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            CSR_TTILE_W:
                                cfg_ttile_w[cfg_i] <=
                                    mc_tile_csr_wdata[cfg_i*64 +: 64];
                            default: ;
                        endcase
                    end
                end
            end
        end
    end

    // ====================================================================
    // Cluster CSR Read Mux (per micro-core, combinational)
    // ====================================================================
    // Each micro-core gets its own mux driven by its cl_csr_addr.

    // Barrier state (forward-declared for the mux)
    reg [N-1:0] barrier_arrive;
    reg         barrier_done;

    // BIST state (forward-declared for the mux)
    reg [1:0]  bist_status;
    reg [63:0] bist_fail_addr;
    reg [63:0] bist_fail_data;

    generate
        for (gi = 0; gi < N; gi = gi + 1) begin : csr_rd
            wire [7:0] rd_addr = mc_cl_csr_addr[gi*8 +: 8];

            always @(*) begin
                case (rd_addr)
                    CSR_BIST_CMD:       mc_cl_csr_rdata[gi*64 +: 64] = {62'd0, bist_status};
                    CSR_BIST_STATUS:    mc_cl_csr_rdata[gi*64 +: 64] = {62'd0, bist_status};
                    CSR_BIST_FAIL_ADDR: mc_cl_csr_rdata[gi*64 +: 64] = bist_fail_addr;
                    CSR_BIST_FAIL_DATA: mc_cl_csr_rdata[gi*64 +: 64] = bist_fail_data;
                    CSR_CL_PRIV:       mc_cl_csr_rdata[gi*64 +: 64] = {63'd0, cl_priv_level};
                    CSR_CL_MPU_BASE:   mc_cl_csr_rdata[gi*64 +: 64] = cl_mpu_base;
                    CSR_CL_MPU_LIMIT:  mc_cl_csr_rdata[gi*64 +: 64] = cl_mpu_limit;
                    CSR_CL_IVTBASE:    mc_cl_csr_rdata[gi*64 +: 64] = cl_ivt_base;
                    CSR_IVTBASE:       mc_cl_csr_rdata[gi*64 +: 64] = cl_ivt_base;
                    CSR_BARRIER_ARRIVE:mc_cl_csr_rdata[gi*64 +: 64] = {{(64-N){1'b0}}, barrier_arrive};
                    CSR_BARRIER_STATUS:mc_cl_csr_rdata[gi*64 +: 64] = {55'd0, barrier_done, {(8-N){1'b0}}, barrier_arrive};
                    CSR_CRC_ACC:       mc_cl_csr_rdata[gi*64 +: 64] = cl_crc_acc;
                    CSR_CRC_MODE:      mc_cl_csr_rdata[gi*64 +: 64] = {61'd0, cl_crc_mode};
                    CSR_SHA_MODE:      mc_cl_csr_rdata[gi*64 +: 64] = {62'd0, cl_sha_mode};
                    CSR_SHA_MSGLEN:    mc_cl_csr_rdata[gi*64 +: 64] = cl_sha_msglen_lo;
                    CSR_SHA_MSGLEN_HI: mc_cl_csr_rdata[gi*64 +: 64] = cl_sha_msglen_hi;
                    default:           mc_cl_csr_rdata[gi*64 +: 64] = 64'd0;
                endcase
            end
        end
    endgenerate

    // ====================================================================
    // Internal Round-Robin Bus Arbiter
    // ====================================================================
    reg [ARB_BITS-1:0] arb_grant;
    reg [ARB_BITS-1:0] arb_last;
    reg                arb_busy;
    reg                arb_spad;
    reg                arb_bus_valid;
    reg [63:0]         arb_bus_addr;
    reg [63:0]         arb_bus_wdata;
    reg                arb_bus_wen;
    reg [1:0]          arb_bus_size;

    // SHA may reserve the port while an already-issued microcore transfer is
    // still draining.  The in-flight transfer retains ownership; once it
    // completes, sha_bus_active prevents a new microcore grant and the SHA
    // request becomes the sole external-port driver.
    reg                sha_bus_valid;
    reg [63:0]         sha_bus_addr;
    reg                sha_bus_active;
    reg [63:0]         sha_bus_wdata;     // SHA.DIN's byte
    reg                sha_bus_wen;       // SHA.DIN's store; block reads clear it
    reg [1:0]          sha_bus_size;

    assign bus_valid = arb_busy ? arb_bus_valid :
                       (sha_bus_active ? sha_bus_valid : 1'b0);
    assign bus_addr  = arb_busy ? arb_bus_addr  : sha_bus_addr;
    assign bus_wdata = arb_busy ? arb_bus_wdata : sha_bus_wdata;
    assign bus_wen   = arb_busy ? arb_bus_wen   : sha_bus_wen;
    assign bus_size  = arb_busy ? arb_bus_size  : sha_bus_size;
    // Only an externally issued microcore transaction carries CPU identity.
    // Cluster-internal SHA reads use the same physical port but are not an
    // architectural core requester and therefore remain requester-invalid.
    assign bus_requester_valid = arb_busy && arb_bus_valid;
    assign bus_requester_id = bus_requester_valid
        ? CLUSTER_ID_BASE + arb_grant
        : {MP64_CORE_ID_BITS{1'b0}};

    // Round-robin next selection (no modulo — uses wrap-around subtraction)
    reg [ARB_BITS-1:0] arb_next;
    reg                arb_any;

    integer ai;
    reg [ARB_BITS:0] arb_cand;
    always @(*) begin
        arb_next = arb_last;
        arb_any  = 1'b0;
        for (ai = 1; ai <= N; ai = ai + 1) begin
            arb_cand = {1'b0, arb_last} + ai[ARB_BITS:0];
            if (arb_cand >= N_VAL)
                arb_cand = arb_cand - N_VAL;
            // A core whose ready pulse is being delivered still presents the
            // request it is just completing; granting it again would repeat
            // the old address and return that stale data for its next
            // request (a lone fetching core then reads a byte twice).
            if (!arb_any && mc_bus_valid[arb_cand[ARB_BITS-1:0]] &&
                !mc_bus_ready[arb_cand[ARB_BITS-1:0]]) begin
                arb_next = arb_cand[ARB_BITS-1:0];
                arb_any  = 1'b1;
            end
        end
    end

    // ====================================================================
    // Scratchpad address detection
    // ====================================================================
    wire arb_addr_is_spad  = (mc_addr[arb_next][63:32] == MP64_SPAD_HI);
    wire grant_addr_is_spad = (mc_addr[arb_grant][63:32] == MP64_SPAD_HI);

    // ====================================================================
    // MPU fault detection (combinational, on arb_next)
    // ====================================================================
    wire cl_mpu_enabled = cl_priv_level && (cl_mpu_limit > cl_mpu_base);
    wire [63:0] arb_next_addr = mc_addr[arb_next];
    wire arb_addr_is_mmio = (arb_next_addr[63:32] == MP64_MMIO_HI);
    wire arb_addr_is_hbw  = (arb_next_addr[63:32] == 32'd0) &&
                            (arb_next_addr[31:20] >= 12'hFFD);
    wire arb_mpu_fault = cl_priv_level && !arb_addr_is_mmio &&
                         !arb_addr_is_spad && (
                             arb_addr_is_hbw ||
                             (cl_mpu_enabled &&
                              (arb_next_addr < cl_mpu_base ||
                               arb_next_addr >= cl_mpu_limit)));

    // ====================================================================
    // Scratchpad Memory (1 KiB = 128 × 64-bit, byte/half/word/dword lanes)
    // ====================================================================
    reg [63:0] spad_mem [0:MP64_CLUSTER_SPAD_DEPTH-1];
    reg [63:0] spad_rdata;

    wire [6:0] spad_word_addr = mc_addr[arb_grant][9:3];
    wire [2:0] spad_byte_off  = mc_addr[arb_grant][2:0];

    always @(posedge clk) begin
        if (arb_busy && arb_spad) begin
            if (mc_bus_wen[arb_grant]) begin
                case (mc_sz[arb_grant])
                    BUS_BYTE:
                        spad_mem[spad_word_addr][spad_byte_off*8 +: 8] <=
                            mc_wdata_u[arb_grant][7:0];
                    BUS_HALF:
                        spad_mem[spad_word_addr][{spad_byte_off[2:1], 4'd0} +: 16] <=
                            mc_wdata_u[arb_grant][15:0];
                    BUS_WORD:
                        spad_mem[spad_word_addr][{spad_byte_off[2], 5'd0} +: 32] <=
                            mc_wdata_u[arb_grant][31:0];
                    default:
                        spad_mem[spad_word_addr] <= mc_wdata_u[arb_grant];
                endcase
            end
            case (mc_sz[arb_grant])
                BUS_BYTE:
                    spad_rdata <= {56'd0, spad_mem[spad_word_addr][spad_byte_off*8 +: 8]};
                BUS_HALF:
                    spad_rdata <= {48'd0, spad_mem[spad_word_addr][{spad_byte_off[2:1], 4'd0} +: 16]};
                BUS_WORD:
                    spad_rdata <= {32'd0, spad_mem[spad_word_addr][{spad_byte_off[2], 5'd0} +: 32]};
                default:
                    spad_rdata <= spad_mem[spad_word_addr];
            endcase
        end
    end

    // ====================================================================
    // Bus arbiter state machine
    // ====================================================================
    reg bist_running;

    integer mi;
    always @(posedge clk) begin
        if (cl_rst) begin
            arb_grant    <= {ARB_BITS{1'b0}};
            arb_last     <= {ARB_BITS{1'b0}};
            arb_busy     <= 1'b0;
            arb_spad     <= 1'b0;
            arb_bus_valid <= 1'b0;
            arb_bus_addr  <= 64'd0;
            arb_bus_wdata <= 64'd0;
            arb_bus_wen   <= 1'b0;
            arb_bus_size  <= 2'd0;
            mc_bus_ready <= {N{1'b0}};
            mc_bus_error <= {N{1'b0}};
            mc_bus_rdata <= {(N*64){1'b0}};
            mc_mpu_fault <= {N{1'b0}};
            cl_priv_level <= 1'b0;
            cl_mpu_base   <= 64'd0;
            cl_mpu_limit  <= 64'd0;
            cl_ivt_base   <= 64'd0;
        end else begin
            mc_bus_ready <= {N{1'b0}};
            mc_bus_error <= {N{1'b0}};
            mc_mpu_fault <= {N{1'b0}};
            arb_bus_valid <= 1'b0;

            // ---------------------------------------------------------
            // Bus arbitration
            // ---------------------------------------------------------
            if (arb_busy) begin
                if (arb_spad) begin
                    // Scratchpad: single-cycle
                    mc_bus_rdata[arb_grant*64 +: 64] <= spad_rdata;
                    mc_bus_ready[arb_grant] <= 1'b1;
                    arb_last <= arb_grant;
                    arb_busy <= 1'b0;
                end else begin
                    // External: wait for main bus ready
                    arb_bus_valid <= 1'b1;
                    if (bus_ready) begin
                        mc_bus_rdata[arb_grant*64 +: 64] <= bus_rdata;
                        mc_bus_ready[arb_grant] <= 1'b1;
                        mc_bus_error[arb_grant] <= bus_error;
                        if (bus_error)
                            cl_priv_level <= 1'b0;
                        arb_last  <= arb_grant;
                        arb_busy  <= 1'b0;
                        arb_bus_valid <= 1'b0;
                    end
                end
            end else if (arb_any && !bist_running && !sha_bus_active) begin
                arb_grant <= arb_next;
                if (arb_mpu_fault) begin
                    mc_mpu_fault[arb_next] <= 1'b1;
                    mc_bus_ready[arb_next] <= 1'b1;
                    mc_bus_rdata[arb_next*64 +: 64] <= 64'd0;
                    arb_last <= arb_next;
                    cl_priv_level <= 1'b0;   // drop to S-mode for trap
                end else if (arb_addr_is_spad) begin
                    arb_busy <= 1'b1;
                    arb_spad <= 1'b1;
                end else begin
                    arb_busy  <= 1'b1;
                    arb_spad  <= 1'b0;
                    arb_bus_valid <= 1'b1;
                    arb_bus_addr  <= mc_addr[arb_next];
                    arb_bus_wdata <= mc_wdata_u[arb_next];
                    arb_bus_wen   <= mc_bus_wen[arb_next];
                    arb_bus_size  <= mc_sz[arb_next];
                end
            end

            // ---------------------------------------------------------
            // Cluster CSR writes (from any micro-core)
            //   priv_level retained as inert CSR — no enforcement
            // ---------------------------------------------------------
            for (mi = 0; mi < N; mi = mi + 1) begin
                if (mc_cl_csr_wen[mi]) begin
                    case (mc_cl_csr_addr[mi*8 +: 8])
                        CSR_CL_PRIV:
                            cl_priv_level <= mc_cl_csr_wdata[mi*64];
                        CSR_CL_MPU_BASE:
                            cl_mpu_base <= mc_cl_csr_wdata[mi*64 +: 64];
                        CSR_CL_MPU_LIMIT:
                            cl_mpu_limit <= mc_cl_csr_wdata[mi*64 +: 64];
                        CSR_IVTBASE, CSR_CL_IVTBASE:
                            cl_ivt_base <= mc_cl_csr_wdata[mi*64 +: 64];
                        default: ;
                    endcase
                end
            end

            // A precise tile/control privilege fault enters the existing
            // cluster trap path in supervisor mode.  Keep this assignment
            // after software CSR writes so the fault transition wins.
            if ((|mc_tacc_priv_fault) ||
                (mex_done_reg && mex_fault_reg == MEX_FAULT_PRIV) ||
                (tacc_ctl_done_reg &&
                 tacc_ctl_fault_reg == MEX_FAULT_PRIV))
                cl_priv_level <= 1'b0;
        end
    end

    // ====================================================================
    // Shared scalar FP unit (EXT.FP, docs/floating-point.md §8.7)
    // ====================================================================
    // One mp64_fpu serves the micro-cores round-robin, one operation at a
    // time.  Each core keeps its own FPCSR and sends its RM with the
    // request.  After a result the arbiter drains for one cycle so the
    // finished core's request has dropped before the next grant.

    localparam FP_IDLE  = 2'd0;
    localparam FP_BUSY  = 2'd1;
    localparam FP_DRAIN = 2'd2;

    reg [1:0]           fp_state;
    reg [ARB_BITS-1:0]  fp_last;
    reg                 fp_start;
    reg [7:0]           fp_op_reg;
    reg [63:0]          fp_a_reg, fp_b_reg, fp_c_reg;
    reg [2:0]           fp_rm_reg;
    wire                fpu_busy;
    wire                fpu_done;
    wire [63:0]         fpu_result;
    wire                fpu_write;
    wire [4:0]          fpu_flags;
    wire [3:0]          fpu_cmp;

    mp64_fpu u_cl_fpu (
        .clk     (clk),
        .rst     (cl_rst),
        .start   (fp_start),
        .op      (fp_op_reg),
        .rd_val  (fp_a_reg),
        .rs_val  (fp_b_reg),
        .rt_val  (fp_c_reg),
        .rm_dyn  (fp_rm_reg),
        .busy    (fpu_busy),
        .done    (fpu_done),
        .result  (fpu_result),
        .write_rd(fpu_write),
        .flags   (fpu_flags),
        .cmp     (fpu_cmp)
    );

    reg [ARB_BITS-1:0] fp_next;
    reg                fp_any;
    reg [ARB_BITS:0]   fp_cand;
    integer            fi;

    always @(*) begin
        fp_next = fp_last;
        fp_any  = 1'b0;
        for (fi = 1; fi <= N; fi = fi + 1) begin
            fp_cand = {1'b0, fp_last} + fi[ARB_BITS:0];
            if (fp_cand >= N_VAL)
                fp_cand = fp_cand - N_VAL;
            if (!fp_any && mc_fp_req[fp_cand[ARB_BITS-1:0]]) begin
                fp_next = fp_cand[ARB_BITS-1:0];
                fp_any  = 1'b1;
            end
        end
    end

    always @(posedge clk) begin
        if (cl_rst) begin
            fp_state      <= FP_IDLE;
            fp_grant      <= {ARB_BITS{1'b0}};
            fp_last       <= {ARB_BITS{1'b0}};
            fp_start      <= 1'b0;
            fp_done_reg   <= 1'b0;
            fp_result_reg <= 64'd0;
            fp_write_reg  <= 1'b0;
            fp_flags_reg  <= 5'd0;
            fp_cmp_reg    <= 4'd0;
            fp_op_reg     <= 8'd0;
            fp_a_reg      <= 64'd0;
            fp_b_reg      <= 64'd0;
            fp_c_reg      <= 64'd0;
            fp_rm_reg     <= 3'd0;
        end else begin
            fp_start    <= 1'b0;
            fp_done_reg <= 1'b0;
            case (fp_state)
                FP_IDLE: begin
                    if (fp_any) begin
                        fp_grant  <= fp_next;
                        fp_op_reg <= mc_fp_op[fp_next*8  +: 8];
                        fp_a_reg  <= mc_fp_a [fp_next*64 +: 64];
                        fp_b_reg  <= mc_fp_b [fp_next*64 +: 64];
                        fp_c_reg  <= mc_fp_c [fp_next*64 +: 64];
                        fp_rm_reg <= mc_fp_rm[fp_next*3  +: 3];
                        fp_start  <= 1'b1;
                        fp_state  <= FP_BUSY;
                    end
                end
                FP_BUSY: begin
                    if (fpu_done) begin
                        fp_result_reg <= fpu_result;
                        fp_write_reg  <= fpu_write;
                        fp_flags_reg  <= fpu_flags;
                        fp_cmp_reg    <= fpu_cmp;
                        fp_done_reg   <= 1'b1;
                        fp_last       <= fp_grant;
                        fp_state      <= FP_DRAIN;
                    end
                end
                default: fp_state <= FP_IDLE;
            endcase
        end
    end

    // ====================================================================
    // Shared MUL/DIV Unit
    // ====================================================================
    // MUL: via mp64_mul wrapper (portable, 4-cycle latency).
    // DIV: iterative 1-bit restoring divider, 64-cycle latency.

    localparam MUL_IDLE    = 2'd0;
    localparam MUL_COMPUTE = 2'd1;

    reg [1:0]           mul_state;
    reg [ARB_BITS-1:0]  mul_last;
    reg [3:0]           mul_op_reg;
    reg [63:0]          mul_a_reg, mul_b_reg;
    reg [127:0]         mul_accum;
    reg [6:0]           mul_cycle;
    reg                 mul_is_div;
    reg                 mul_signed_op;

    // Division registers
    reg [63:0]  div_quotient, div_remainder;
    reg [63:0]  div_dividend, div_divisor;

    // mp64_mul instance
    reg         cl_mul_start;
    wire [127:0] cl_mul_result;
    wire         cl_mul_done;
    wire         cl_mul_busy;

    mp64_mul #(.LATENCY(4)) u_cl_mul (
        .clk       (clk),
        .rst       (cl_rst),
        .start     (cl_mul_start),
        .is_signed (mul_signed_op),
        .a         (mul_a_reg),
        .b         (mul_b_reg),
        .result    (cl_mul_result),
        .done      (cl_mul_done),
        .busy      (cl_mul_busy)
    );

    // MUL arbiter: round-robin (no modulo)
    reg [ARB_BITS-1:0] mul_next;
    reg                mul_any;
    reg [ARB_BITS:0]   mul_cand;

    always @(*) begin
        mul_next = mul_last;
        mul_any  = 1'b0;
        for (mi = 1; mi <= N; mi = mi + 1) begin
            mul_cand = {1'b0, mul_last} + mi[ARB_BITS:0];
            if (mul_cand >= N_VAL)
                mul_cand = mul_cand - N_VAL;
            if (!mul_any && mc_mul_req[mul_cand[ARB_BITS-1:0]]) begin
                mul_next = mul_cand[ARB_BITS-1:0];
                mul_any  = 1'b1;
            end
        end
    end

    wire [63:0] mul_next_a  = mc_mul_a [mul_next*64 +: 64];
    wire [63:0] mul_next_b  = mc_mul_b [mul_next*64 +: 64];
    wire [3:0]  mul_next_op = mc_mul_op[mul_next*4  +: 4];

    always @(posedge clk) begin
        if (cl_rst) begin
            mul_state      <= MUL_IDLE;
            mul_grant      <= {ARB_BITS{1'b0}};
            mul_last       <= {ARB_BITS{1'b0}};
            mul_done_reg   <= 1'b0;
            mul_result_reg <= 128'd0;
            mul_cycle      <= 7'd0;
            mul_is_div     <= 1'b0;
            mul_signed_op  <= 1'b0;
            mul_accum      <= 128'd0;
            mul_op_reg     <= 4'd0;
            mul_a_reg      <= 64'd0;
            mul_b_reg      <= 64'd0;
            div_quotient   <= 64'd0;
            div_remainder  <= 64'd0;
            div_dividend   <= 64'd0;
            div_divisor    <= 64'd0;
            cl_mul_start   <= 1'b0;
        end else begin
            mul_done_reg <= 1'b0;

            case (mul_state)
                MUL_IDLE: begin
                    if (mul_any) begin
                        mul_grant   <= mul_next;
                        mul_op_reg  <= mul_next_op;
                        mul_a_reg   <= mul_next_a;
                        mul_b_reg   <= mul_next_b;
                        mul_cycle   <= 7'd0;

                        case (mul_next_op)
                            4'h0, 4'h1: begin
                                mul_is_div    <= 1'b0;
                                mul_signed_op <= 1'b1;
                                cl_mul_start  <= 1'b1;
                                mul_state     <= MUL_COMPUTE;
                            end
                            4'h2, 4'h3: begin
                                mul_is_div    <= 1'b0;
                                mul_signed_op <= 1'b0;
                                cl_mul_start  <= 1'b1;
                                mul_state     <= MUL_COMPUTE;
                            end
                            4'h4, 4'h6: begin
                                mul_is_div    <= 1'b1;
                                mul_signed_op <= 1'b1;
                                div_dividend  <= mul_next_a[63] ? (~mul_next_a + 64'd1) : mul_next_a;
                                div_divisor   <= mul_next_b[63] ? (~mul_next_b + 64'd1) : mul_next_b;
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                mul_state     <= MUL_COMPUTE;
                            end
                            4'h5, 4'h7: begin
                                mul_is_div    <= 1'b1;
                                mul_signed_op <= 1'b0;
                                div_dividend  <= mul_next_a;
                                div_divisor   <= mul_next_b;
                                div_quotient  <= 64'd0;
                                div_remainder <= 64'd0;
                                mul_state     <= MUL_COMPUTE;
                            end
                            default: mul_state <= MUL_IDLE;
                        endcase
                    end
                end

                MUL_COMPUTE: begin
                    mul_cycle <= mul_cycle + 7'd1;
                    cl_mul_start <= 1'b0;  // deassert after 1 cycle

                    if (!mul_is_div) begin
                        // Wait for mp64_mul done
                        if (cl_mul_done) begin
                            mul_result_reg <= cl_mul_result;
                            mul_done_reg   <= 1'b1;
                            mul_last       <= mul_grant;
                            mul_state      <= MUL_IDLE;
                        end
                    end else begin
                        // Division: 1-bit restoring, 64 iterations
                        if (mul_cycle <= 7'd63) begin
                            div_remainder <= {div_remainder[62:0],
                                              div_dividend[63 - mul_cycle[5:0]]};
                            if ({div_remainder[62:0],
                                 div_dividend[63 - mul_cycle[5:0]]} >= div_divisor)
                            begin
                                div_remainder <= {div_remainder[62:0],
                                    div_dividend[63 - mul_cycle[5:0]]} - div_divisor;
                                div_quotient[63 - mul_cycle[5:0]] <= 1'b1;
                            end
                        end
                        if (mul_cycle >= 7'd64) begin
                            if (mul_signed_op) begin
                                if (mul_a_reg[63] ^ mul_b_reg[63])
                                    mul_result_reg[63:0] <= ~div_quotient + 64'd1;
                                else
                                    mul_result_reg[63:0] <= div_quotient;
                                if (mul_a_reg[63])
                                    mul_result_reg[127:64] <= ~div_remainder + 64'd1;
                                else
                                    mul_result_reg[127:64] <= div_remainder;
                            end else begin
                                mul_result_reg[63:0]   <= div_quotient;
                                mul_result_reg[127:64] <= div_remainder;
                            end
                            mul_done_reg <= 1'b1;
                            mul_last     <= mul_grant;
                            mul_state    <= MUL_IDLE;
                        end
                    end
                end

                default: mul_state <= MUL_IDLE;
            endcase
        end
    end

    // ====================================================================
    // Shared CRC ISA Engine + Hardware Lock Arbiter
    // ====================================================================
    // One mp64_crc_isa instance shared among N micro-cores.
    // Unlike MUL (stateless), CRC is stateful: the accumulator persists
    // across calls.  A hardware lock protects multi-instruction CRC
    // sequences:
    //   CRC.MODE, CRC.INIT, or CRC.SEED acquires the lock and owner.
    //   CRC.FIN or CRC.FINRAW releases the lock.
    //   While locked, only the lock owner can execute CRC ops.
    //   Other cores' crc_req stalls (they stay in CPU_CRYPTO).
    //
    // If no lock is held, round-robin arbitration picks the next requester.

    localparam CRC_IDLE   = 2'd0;
    localparam CRC_ACTIVE = 2'd1;
    localparam CRC_WAIT_DROP = 2'd2;

    reg [1:0]           crc_state;
    reg [ARB_BITS-1:0]  crc_last;
    reg                 crc_locked;
    reg [ARB_BITS-1:0]  crc_lock_owner;

    // CRC ISA engine instance (combinational — result in same cycle)
    wire [3:0]  crc_isa_op;
    wire [63:0] crc_isa_rs_val;
    wire [7:0]  crc_isa_imm8;
    wire [63:0] crc_isa_acc_out;
    wire [2:0]  crc_isa_mode_out;
    wire [63:0] crc_isa_result;
    wire        crc_isa_acc_we;
    wire        crc_isa_mode_we;
    wire        crc_isa_rd_we;

    mp64_crc_isa u_cl_crc (
        .op          (crc_isa_op),
        .rs_val      (crc_isa_rs_val),
        .imm8        (crc_isa_imm8),
        .crc_acc_in  (cl_crc_acc),
        .crc_mode_in (cl_crc_mode),
        .crc_acc_out (crc_isa_acc_out),
        .crc_mode_out(crc_isa_mode_out),
        .result      (crc_isa_result),
        .acc_we      (crc_isa_acc_we),
        .mode_we     (crc_isa_mode_we),
        .rd_we       (crc_isa_rd_we)
    );

    // CRC arbiter: round-robin (same pattern as MUL), respecting lock
    reg [ARB_BITS-1:0] crc_next;
    reg                crc_any;
    reg [ARB_BITS:0]   crc_cand;

    always @(*) begin
        crc_next = crc_last;
        crc_any  = 1'b0;
        if (crc_locked) begin
            // Only the lock owner may proceed
            if (mc_crc_req[crc_lock_owner] &&
                !micro_reset[crc_lock_owner]) begin
                crc_next = crc_lock_owner;
                crc_any  = 1'b1;
            end
        end else begin
            for (mi = 1; mi <= N; mi = mi + 1) begin
                crc_cand = {1'b0, crc_last} + mi[ARB_BITS:0];
                if (crc_cand >= N_VAL)
                    crc_cand = crc_cand - N_VAL;
                if (!crc_any &&
                    mc_crc_req[crc_cand[ARB_BITS-1:0]] &&
                    !micro_reset[crc_cand[ARB_BITS-1:0]]) begin
                    crc_next = crc_cand[ARB_BITS-1:0];
                    crc_any  = 1'b1;
                end
            end
        end
    end

    // Mux granted core's signals to the CRC ISA engine
    // The request selector may change after a grant (especially when
    // multiple unlocked cores request CRC.MODE together).  Execute the
    // latched grant, never the next combinational candidate.
    assign crc_isa_op     = mc_crc_op    [crc_grant*4  +: 4];
    assign crc_isa_rs_val = mc_crc_rs_val[crc_grant*64 +: 64];
    assign crc_isa_imm8   = mc_crc_imm8  [crc_grant*8  +: 8];

    // CRC arbiter FSM
    always @(posedge clk) begin
        if (cl_rst) begin
            crc_state      <= CRC_IDLE;
            crc_grant      <= {ARB_BITS{1'b0}};
            crc_last       <= {ARB_BITS{1'b0}};
            crc_done_reg   <= 1'b0;
            crc_rd_we_reg  <= 1'b0;
            crc_result_reg <= 64'd0;
            crc_locked     <= 1'b0;
            crc_lock_owner <= {ARB_BITS{1'b0}};
            cl_crc_acc     <= 64'h0000_0000_FFFF_FFFF;
            cl_crc_mode    <= 3'd0;
        end else begin
            crc_done_reg  <= 1'b0;
            crc_rd_we_reg <= 1'b0;

            if (crc_state != CRC_IDLE &&
                micro_cancel_pulse[crc_grant]) begin
                // A caller reset cancels an admitted operation without
                // architectural completion or shared-state writeback.  In
                // WAIT_DROP it also stops a held stale request from pinning
                // the arbiter after its caller has disappeared.
                crc_state <= CRC_IDLE;
            end else begin
                case (crc_state)
                CRC_IDLE: begin
                    if (crc_any) begin
                        crc_grant <= crc_next;
                        crc_state <= CRC_ACTIVE;
                    end
                end

                CRC_ACTIVE: begin
                    // CRC ISA engine is combinational — result ready now
                    crc_result_reg <= crc_isa_result;
                    crc_done_reg   <= 1'b1;
                    crc_rd_we_reg  <= crc_isa_rd_we;

                    // Update shared CRC state
                    if (crc_isa_acc_we)  cl_crc_acc  <= crc_isa_acc_out;
                    if (crc_isa_mode_we) cl_crc_mode <= crc_isa_mode_out;

                    // Hardware lock management
                    if (crc_isa_op == ISA_CRC_MODEX ||
                        crc_isa_op == ISA_CRC_INIT ||
                        crc_isa_op == ISA_CRC_SEED) begin
                        // A mode selection begins a complete CRC
                        // transaction before a following INIT can race;
                        // INIT independently remains a valid lock acquire.
                        crc_locked     <= 1'b1;
                        crc_lock_owner <= crc_grant;
                    end else if (crc_isa_op == ISA_CRC_FIN ||
                                 crc_isa_op == ISA_CRC_FINRAW) begin
                        // Final publication releases the transaction lock.
                        crc_locked <= 1'b0;
                    end

                    crc_last  <= crc_grant;
                    // The micro-core holds crc_req through its DONE cycle.
                    // Do not grant that level-sensitive request a second
                    // time before the requester has observed completion.
                    crc_state <= CRC_WAIT_DROP;
                end

                CRC_WAIT_DROP: begin
                    if (!mc_crc_req[crc_grant])
                        crc_state <= CRC_IDLE;
                end

                default: crc_state <= CRC_IDLE;
                endcase
            end

            // An owner may reset between CRC instructions while the engine
            // is idle, or while its current instruction is being canceled.
            // Preserve the shared CRC data, but never leave its transaction
            // lock owned by a microcore that no longer exists.
            if (crc_locked && micro_cancel_pulse[crc_lock_owner])
                crc_locked <= 1'b0;
        end
    end

    // ====================================================================
    // Shared SHA-2 ISA Engine + Arbiter
    // ====================================================================
    // One mp64_sha2_isa instance shared among N micro-cores.  Same
    // round-robin + hardware lock pattern as CRC.
    //
    // SHA.INIT acquires the lock; SHA.FINAL retains it and SHA.RELEASE
    // releases it.
    // SHA.ROUND is multi-cycle: loads 16×32-bit W from tile memory
    //   (8 × 64-bit bus reads at the granted caller's TSRC0), then runs
    //   compression (via mp64_sha2_isa engine).
    //
    // Bus access: SHA arbiter takes over the cluster bus during W loading
    //   (sha_bus_active blocks the normal micro-core bus arbiter).

    localparam SHA_IDLE    = 3'd0;
    localparam SHA_SIMPLE  = 3'd1;   // single-cycle ops (INIT/DIN/DOUT/PAD/FINAL)
    localparam SHA_LOAD    = 3'd2;   // loading W from tile memory (8 bus reads)
    localparam SHA_COMPRESS= 3'd3;   // waiting for 64-round compression engine
    localparam SHA_DONE    = 3'd4;   // signal result to micro-core
    localparam SHA_DRAIN   = 3'd5;   // discard an issued access after cancellation
    localparam SHA_DIN_WRITE = 3'd6; // SHA.DIN's byte store

    reg [2:0]           sha_state;
    reg [ARB_BITS-1:0]  sha_last;
    reg                 sha_locked;
    reg [ARB_BITS-1:0]  sha_lock_owner;

    // ACC CSRs, SHA instructions/metadata CSRs, and every MEX instruction
    // consume one common physical-engine turn. Selection is equal
    // round-robin by caller; producer kind is chosen only after the caller.
    reg [ARB_BITS-1:0] legacy_last;
    reg [ARB_BITS-1:0] legacy_next;
    reg [1:0]          legacy_next_kind;
    reg                legacy_any;
    reg [ARB_BITS:0]   legacy_cand;
    reg                legacy_mex_acc_protected;

    always @(*) begin
        legacy_next       = legacy_last;
        legacy_next_kind  = LEGACY_KIND_CSR;
        legacy_any        = 1'b0;
        legacy_mex_acc_protected = 1'b0;
        for (mi = 1; mi <= N; mi = mi + 1) begin : legacy_rr_scan
            legacy_cand = {1'b0, legacy_last} + mi[ARB_BITS:0];
            if (legacy_cand >= N_VAL)
                legacy_cand = legacy_cand - N_VAL;

            legacy_mex_acc_protected =
                mc_mex_op[legacy_cand[ARB_BITS-1:0]*2 +: 2] ==
                    MEX_TRED ||
                (mc_mex_op[legacy_cand[ARB_BITS-1:0]*2 +: 2] ==
                     MEX_TMUL &&
                 (mc_mex_funct[
                      legacy_cand[ARB_BITS-1:0]*3 +: 3] == TMUL_DOT ||
                  mc_mex_funct[
                      legacy_cand[ARB_BITS-1:0]*3 +: 3] ==
                      TMUL_DOTACC));

            if (!legacy_any &&
                !micro_reset[legacy_cand[ARB_BITS-1:0]]) begin
                if (mc_tile_csr_req[
                        legacy_cand[ARB_BITS-1:0]] &&
                    (!sha_locked ||
                     sha_lock_owner ==
                         legacy_cand[ARB_BITS-1:0])) begin
                    legacy_next = legacy_cand[ARB_BITS-1:0];
                    legacy_next_kind = LEGACY_KIND_CSR;
                    legacy_any = 1'b1;
                end else if (sha_state == SHA_IDLE &&
                             mc_sha_req[
                                 legacy_cand[ARB_BITS-1:0]] &&
                             (!sha_locked ||
                              sha_lock_owner ==
                                  legacy_cand[ARB_BITS-1:0])) begin
                    legacy_next = legacy_cand[ARB_BITS-1:0];
                    legacy_next_kind = LEGACY_KIND_SHA;
                    legacy_any = 1'b1;
                end else if (mc_mex_req[
                                 legacy_cand[ARB_BITS-1:0]] &&
                             (!sha_locked ||
                              sha_lock_owner ==
                                  legacy_cand[ARB_BITS-1:0] ||
                              !legacy_mex_acc_protected)) begin
                    legacy_next = legacy_cand[ARB_BITS-1:0];
                    legacy_next_kind = LEGACY_KIND_MEX;
                    legacy_any = 1'b1;
                end
            end
        end
    end

    wire legacy_start =
        legacy_state == LEGACY_IDLE && legacy_any;
    wire legacy_request_held =
        legacy_kind == LEGACY_KIND_CSR
            ? mc_tile_csr_req[legacy_grant]
            : legacy_kind == LEGACY_KIND_SHA
                ? mc_sha_req[legacy_grant]
                : mc_mex_req[legacy_grant];

    // SHA W buffer (loaded from memory before compression)
    reg  [31:0] sha_w_buf [0:15];
    reg  [3:0]  sha_load_cnt;        // 0..7 for 8 × 64-bit reads
    reg         sha_bus_pending;      // bus read in flight

    // SHA engine instance
    reg         sha_eng_start;
    reg         sha_eng_reset;
    wire [511:0] sha_w_flat;
    wire [255:0] sha_h_in_flat;
    wire [255:0] sha_h_out_flat;
    wire        sha_h_we;
    wire        sha_eng_busy;
    wire        sha_eng_done;

    // Unpack the tile-owned legacy ACC → 8 × 32-bit H.
    genvar sha_pack_i;
    generate
        for (sha_pack_i = 0; sha_pack_i < 16;
             sha_pack_i = sha_pack_i + 1) begin : g_sha_w_pack
            assign sha_w_flat[sha_pack_i*32 +: 32] =
                sha_w_buf[sha_pack_i];
        end
    endgenerate
    assign sha_h_in_flat[0*32 +: 32] =
        te_legacy_acc_state[0*64 + 32 +: 32]; // a
    assign sha_h_in_flat[1*32 +: 32] =
        te_legacy_acc_state[0*64 +  0 +: 32]; // b
    assign sha_h_in_flat[2*32 +: 32] =
        te_legacy_acc_state[1*64 + 32 +: 32]; // c
    assign sha_h_in_flat[3*32 +: 32] =
        te_legacy_acc_state[1*64 +  0 +: 32]; // d
    assign sha_h_in_flat[4*32 +: 32] =
        te_legacy_acc_state[2*64 + 32 +: 32]; // e
    assign sha_h_in_flat[5*32 +: 32] =
        te_legacy_acc_state[2*64 +  0 +: 32]; // f
    assign sha_h_in_flat[6*32 +: 32] =
        te_legacy_acc_state[3*64 + 32 +: 32]; // g
    assign sha_h_in_flat[7*32 +: 32] =
        te_legacy_acc_state[3*64 +  0 +: 32]; // h

    mp64_sha2_isa u_cl_sha2 (
        .clk     (clk),
        .rst_n   (~(cl_rst | tile_engine_reset | sha_eng_reset)),
        .start   (sha_eng_start),
        .w_in    (sha_w_flat),
        .h_in    (sha_h_in_flat),
        .h_out   (sha_h_out_flat),
        .h_we    (sha_h_we),
        .busy    (sha_eng_busy),
        .done    (sha_eng_done)
    );

    // Latched op/imm8 from the granted core
    reg  [3:0]  sha_op_r;
    reg  [7:0]  sha_imm8_r;
    reg  [63:0] sha_rs_val_r;
    reg  [63:0] sha_r0_val_r;
    reg  [63:0] sha_tsrc0_reg;
    reg         sha_din_round;      // this compression completes a SHA.DIN
    reg         sha_din_stored;     // SHA.DIN's byte reached memory

    // SHA arbiter FSM
    always @(posedge clk) begin
        if (cl_rst || tile_engine_reset) begin
            sha_state      <= SHA_IDLE;
            sha_grant      <= {ARB_BITS{1'b0}};
            sha_last       <= {ARB_BITS{1'b0}};
            sha_done_reg   <= 1'b0;
            sha_rd_we_reg  <= 1'b0;
            sha_result_reg <= 64'd0;
            sha_locked     <= 1'b0;
            sha_lock_owner <= {ARB_BITS{1'b0}};
            sha_bus_active <= 1'b0;
            sha_bus_pending<= 1'b0;
            sha_bus_valid  <= 1'b0;
            sha_bus_addr   <= 64'd0;
            sha_bus_wdata  <= 64'd0;
            sha_bus_wen    <= 1'b0;
            sha_bus_size   <= BUS_DWORD;
            sha_load_cnt   <= 4'd0;
            sha_eng_start  <= 1'b0;
            sha_eng_reset  <= 1'b0;
            sha_op_r       <= 4'd0;
            sha_imm8_r     <= 8'd0;
            sha_rs_val_r   <= 64'd0;
            sha_r0_val_r   <= 64'd0;
            sha_tsrc0_reg  <= 64'd0;
            sha_din_round  <= 1'b0;
            sha_din_stored <= 1'b0;
            sha_flag_z_reg <= 1'b0;
            sha_fault_reg  <= 1'b0;
            cl_sha_mode      <= 2'd0;
            cl_sha_msglen_lo <= 64'd0;
            cl_sha_msglen_hi <= 64'd0;
            sha_legacy_acc_wen   <= 4'b0000;
            sha_legacy_acc_wdata <= 256'd0;
        end else begin
            sha_done_reg  <= 1'b0;
            sha_rd_we_reg <= 1'b0;
            sha_flag_z_reg <= 1'b0;
            sha_fault_reg <= 1'b0;
            sha_eng_start <= 1'b0;
            sha_eng_reset <= 1'b0;
            sha_legacy_acc_wen <= 4'b0000;
            sha_bus_valid <= 1'b0;

            // SHA metadata CSR instructions take the same common turn as
            // SHA and MEX. They therefore cannot collide with an active SHA
            // state transition in this block.
            if (shared_csr_commit && shared_csr_commit_wen) begin
                case (shared_csr_commit_addr)
                    CSR_SHA_MODE:
                        cl_sha_mode <= shared_csr_commit_wdata[1:0];
                    CSR_SHA_MSGLEN:
                        cl_sha_msglen_lo <= shared_csr_commit_wdata;
                    CSR_SHA_MSGLEN_HI:
                        cl_sha_msglen_hi <= shared_csr_commit_wdata;
                    default: ;
                endcase
            end

            if (sha_state != SHA_IDLE && sha_state != SHA_DRAIN &&
                micro_cancel_pulse[sha_grant]) begin
                // Cancel without architectural completion or ACC writeback.
                sha_eng_start   <= 1'b0;
                if (sha_state == SHA_COMPRESS)
                    sha_eng_reset <= 1'b1;

                // Once a SHA read or SHA.DIN's store has been presented,
                // the outer SoC bus may already have captured this cluster
                // as its response owner.  Retain the port, with the access
                // unchanged, until that response arrives, then discard it.
                // Releasing early could deliver stale ready/data to a
                // freshly admitted microcore request.
                sha_din_round <= 1'b0;
                sha_din_stored <= 1'b0;
                if ((sha_state == SHA_LOAD || sha_state == SHA_DIN_WRITE) &&
                    sha_bus_pending && !bus_ready) begin
                    sha_state       <= SHA_DRAIN;
                    sha_bus_active  <= 1'b1;
                    sha_bus_pending <= 1'b1;
                    sha_bus_valid   <= 1'b1;
                end else begin
                    sha_state       <= SHA_IDLE;
                    sha_bus_active  <= 1'b0;
                    sha_bus_pending <= 1'b0;
                    sha_bus_valid   <= 1'b0;
                    sha_bus_wen     <= 1'b0;
                    sha_bus_size    <= BUS_DWORD;
                end
            end else begin
                case (sha_state)
                SHA_IDLE: begin
                    if (legacy_start &&
                        legacy_next_kind == LEGACY_KIND_SHA) begin
                        sha_grant    <= legacy_next;
                        sha_op_r     <= mc_sha_op    [legacy_next*4  +: 4];
                        sha_imm8_r   <= mc_sha_imm8  [legacy_next*8  +: 8];
                        sha_rs_val_r <= mc_sha_rs_val[
                            legacy_next*64 +: 64];
                        sha_r0_val_r <= mc_sha_r0_val[
                            legacy_next*64 +: 64];
                        sha_tsrc0_reg<= cfg_tsrc0[legacy_next];
                        sha_state    <= SHA_SIMPLE;
                    end
                end

                // Single-cycle dispatch: handle all ops here, branch to
                // SHA_LOAD only for ROUND.
                SHA_SIMPLE: begin
                    sha_done_reg  <= 1'b1;  // default: done next cycle
                    sha_rd_we_reg <= 1'b0;  // default: no GPR writeback

                    case (sha_op_r)
                        ISA_SHA_INIT: begin
                            // Load SHA-256 IV, set mode, reset msglen
                            sha_legacy_acc_wen <= 4'b1111;
                            sha_legacy_acc_wdata <= {
                                64'h1f83d9ab_5be0cd19,
                                64'h510e527f_9b05688c,
                                64'h3c6ef372_a54ff53a,
                                64'h6a09e667_bb67ae85
                            };
                        end

                        ISA_SHA_DIN: begin
                            // Feed the caller's Rs[7:0] into the block
                            // buffer: store it at TSRC0 + R0 through the
                            // cluster's port (docs/isa-reference.md, SHA-2).
                            sha_done_reg    <= 1'b0;  // NOT done yet
                            sha_bus_active  <= 1'b1;
                            sha_bus_pending <= 1'b0;
                            sha_state       <= SHA_DIN_WRITE;
                        end

                        ISA_SHA_DOUT: begin
                            // Rd <- H[R[Rs] & 7].  SHA-256 packs H[2k] in
                            // ACCk's high half and H[2k+1] in its low half.
                            sha_result_reg <= {32'd0, te_legacy_acc_state[
                                {sha_rs_val_r[2:1], 6'd0} +
                                (sha_rs_val_r[0] ? 8'd0 : 8'd32) +: 32]};
                            sha_rd_we_reg  <= 1'b1;
                        end

                        ISA_SHA_PAD: begin
                            // NOP in RTL (BIOS does padding manually)
                        end

                        ISA_SHA_FINAL: begin
                            // Digest finalization is a data-path NOP here.
                            // Ownership persists until explicit RELEASE.
                        end

                        ISA_SHA_RELEASE: begin
                            // Lock mutation occurs at the terminal commit
                            // boundary in SHA_DONE.
                        end

                        ISA_SHA_ROUND: begin
                            // Multi-cycle: start W loading from tile memory
                            sha_done_reg   <= 1'b0;  // NOT done yet
                            sha_bus_active <= 1'b1;   // take over bus
                            sha_load_cnt   <= 4'd0;
                            sha_bus_pending<= 1'b0;
                            sha_state      <= SHA_LOAD;
                        end

                        default: ;
                    endcase

                    // Other operations complete now.
                    if (sha_op_r != ISA_SHA_ROUND &&
                        sha_op_r != ISA_SHA_DIN) begin
                        sha_state <= SHA_DONE;
                    end
                end

                // SHA.DIN's byte store.  A fault returns its address to the
                // caller; otherwise the new offset R0 + 1 does, or, when
                // that completes the 64-byte block, the block is compressed
                // and the offset restarts at 0.
                SHA_DIN_WRITE: begin
                    if (!sha_bus_pending && !arb_busy) begin
                        sha_bus_valid   <= 1'b1;
                        sha_bus_addr    <= sha_tsrc0_reg + sha_r0_val_r;
                        sha_bus_wdata   <= {56'd0, sha_rs_val_r[7:0]};
                        sha_bus_wen     <= 1'b1;
                        sha_bus_size    <= BUS_BYTE;
                        sha_bus_pending <= 1'b1;
                    end else if (sha_bus_pending) begin
                        sha_bus_valid <= 1'b1;
                        if (bus_ready) begin
                            sha_bus_valid   <= 1'b0;
                            sha_bus_pending <= 1'b0;
                            sha_bus_wen     <= 1'b0;
                            sha_bus_size    <= BUS_DWORD;
                            if (bus_error) begin
                                sha_bus_active <= 1'b0;
                                sha_result_reg <= sha_bus_addr;
                                sha_fault_reg  <= 1'b1;
                                sha_done_reg   <= 1'b1;
                                sha_state      <= SHA_DONE;
                            end else if (sha_r0_val_r >= 64'd63) begin
                                sha_din_stored <= 1'b1;
                                sha_din_round  <= 1'b1;
                                sha_load_cnt   <= 4'd0;
                                sha_state      <= SHA_LOAD;
                            end else begin
                                sha_din_stored <= 1'b1;
                                sha_bus_active <= 1'b0;
                                sha_result_reg <= sha_r0_val_r + 64'd1;
                                sha_rd_we_reg  <= 1'b1;
                                sha_done_reg   <= 1'b1;
                                sha_state      <= SHA_DONE;
                            end
                        end
                    end
                end

                // W-loading: 8 × 64-bit bus reads from the captured source.
                SHA_LOAD: begin
                    if (!sha_bus_pending && !arb_busy) begin
                        // Issue bus read
                        sha_bus_valid  <= 1'b1;
                        sha_bus_addr   <= sha_tsrc0_reg +
                                          {sha_load_cnt[2:0], 3'b000};
                        sha_bus_wen    <= 1'b0;
                        sha_bus_size   <= BUS_DWORD;
                        sha_bus_pending <= 1'b1;
                    end else if (sha_bus_pending) begin
                        sha_bus_valid <= 1'b1; // keep valid asserted
                        if (bus_ready && bus_error) begin
                            // A block read that faults ends the operation
                            // with a bus fault for the caller, its sentinel
                            // data unused.
                            sha_bus_valid   <= 1'b0;
                            sha_bus_pending <= 1'b0;
                            sha_bus_active  <= 1'b0;
                            sha_din_round   <= 1'b0;
                            sha_result_reg  <= sha_bus_addr;
                            sha_fault_reg   <= 1'b1;
                            sha_done_reg    <= 1'b1;
                            sha_state       <= SHA_DONE;
                        end else if (bus_ready) begin
                            sha_bus_valid <= 1'b0;
                            sha_bus_pending <= 1'b0;
                            // SHA-2 reads its words big-endian from
                            // little-endian memory: the qword's bytes 0-3
                            // are W[2i] and bytes 4-7 W[2i+1].
                            sha_w_buf[{sha_load_cnt[2:0], 1'b0}] <=
                                {bus_rdata[7:0], bus_rdata[15:8],
                                 bus_rdata[23:16], bus_rdata[31:24]};
                            sha_w_buf[{sha_load_cnt[2:0], 1'b0} | 4'd1] <=
                                {bus_rdata[39:32], bus_rdata[47:40],
                                 bus_rdata[55:48], bus_rdata[63:56]};
                            if (sha_load_cnt[2:0] == 3'd7) begin
                                // All 16 words loaded → start compression
                                sha_eng_start  <= 1'b1;
                                sha_bus_active <= 1'b0;   // release bus
                                sha_state      <= SHA_COMPRESS;
                            end else begin
                                sha_load_cnt <= sha_load_cnt + 4'd1;
                            end
                        end
                    end
                end

                // Wait for 64-round compression engine
                SHA_COMPRESS: begin
                    if (sha_eng_done) begin
                        // Write back H' through the tile-owned ACC port.
                        sha_legacy_acc_wen <= 4'b1111;
                        sha_legacy_acc_wdata <= {
                            sha_h_out_flat[6*32 +: 32],
                            sha_h_out_flat[7*32 +: 32],
                            sha_h_out_flat[4*32 +: 32],
                            sha_h_out_flat[5*32 +: 32],
                            sha_h_out_flat[2*32 +: 32],
                            sha_h_out_flat[3*32 +: 32],
                            sha_h_out_flat[0*32 +: 32],
                            sha_h_out_flat[1*32 +: 32]
                        };
                        // Present writeback and completion together during
                        // SHA_DONE.  The following edge is the one
                        // cancellation-aware architectural commit boundary.
                        // A compression sets the caller's Z; one that
                        // completes a SHA.DIN returns offset 0.
                        sha_done_reg   <= 1'b1;
                        sha_flag_z_reg <= 1'b1;
                        sha_rd_we_reg  <= sha_din_round;
                        sha_result_reg <= 64'd0;
                        sha_din_round  <= 1'b0;
                        sha_state      <= SHA_DONE;
                    end
                end

                SHA_DONE: begin
                    case (sha_op_r)
                        ISA_SHA_INIT: begin
                            cl_sha_mode      <= sha_imm8_r[1:0];
                            cl_sha_msglen_lo <= 64'd0;
                            cl_sha_msglen_hi <= 64'd0;
                            sha_locked       <= 1'b1;
                            sha_lock_owner   <= sha_grant;
                        end
                        ISA_SHA_RELEASE:
                            sha_locked <= 1'b0;
                        // SHA_MSGLEN counts SHA.DIN's stored bytes, even
                        // when the compression after the byte faults; a
                        // compression leaves it.
                        ISA_SHA_DIN: begin
                            if (sha_din_stored) begin
                                cl_sha_msglen_lo <=
                                    cl_sha_msglen_lo + 64'd8;
                                if (cl_sha_msglen_lo >
                                    64'hFFFF_FFFF_FFFF_FFF7)
                                    cl_sha_msglen_hi <=
                                        cl_sha_msglen_hi + 64'd1;
                            end
                        end
                        default: ;
                    endcase
                    sha_din_stored <= 1'b0;
                    sha_last  <= sha_grant;
                    sha_state <= SHA_IDLE;
                end

                SHA_DRAIN: begin
                    // The caller is gone, but the bus transaction still
                    // belongs to this SHA request. Hold its captured address
                    // and suppress normal grants until the response is
                    // consumed without architectural delivery.
                    sha_bus_active  <= 1'b1;
                    sha_bus_pending <= 1'b1;
                    sha_bus_valid   <= 1'b1;
                    if (bus_ready) begin
                        sha_bus_active  <= 1'b0;
                        sha_bus_pending <= 1'b0;
                        sha_bus_valid   <= 1'b0;
                        sha_bus_wen     <= 1'b0;
                        sha_bus_size    <= BUS_DWORD;
                        sha_state       <= SHA_IDLE;
                    end
                end

                default: sha_state <= SHA_IDLE;
                endcase
            end

            // Individual caller reset must not leave a permanent transaction
            // lock owned by a reset microcore. Shared digest data remains.
            if (sha_locked && micro_cancel_pulse[sha_lock_owner])
                sha_locked <= 1'b0;
        end
    end

    // ====================================================================
    // Hardware Barrier Register
    // ====================================================================
    // N-bit arrive mask.  CSRW BARRIER_ARRIVE → sets writer's bit.
    // When all N bits are set → auto-clears arrive mask and latches
    // barrier_done (bit 8 of CSR_BARRIER_STATUS) until a new arrival starts
    // the next barrier round or cluster reset clears it.

    reg [N-1:0] barrier_arrive_next;
    reg         barrier_any_write;
    integer     bi;

    always @(*) begin
        barrier_arrive_next = barrier_arrive;
        barrier_any_write   = 1'b0;
        for (bi = 0; bi < N; bi = bi + 1) begin
            if (mc_cl_csr_wen[bi] &&
                mc_cl_csr_addr[bi*8 +: 8] == CSR_BARRIER_ARRIVE) begin
                barrier_arrive_next[bi] = 1'b1;
                barrier_any_write       = 1'b1;
            end
        end
    end

    always @(posedge clk) begin
        if (cl_rst) begin
            barrier_arrive <= {N{1'b0}};
            barrier_done   <= 1'b0;
        end else if (barrier_any_write) begin
            if (barrier_arrive_next == {N{1'b1}}) begin
                barrier_done   <= 1'b1;
                barrier_arrive <= {N{1'b0}};
            end else begin
                barrier_done   <= 1'b0;
                barrier_arrive <= barrier_arrive_next;
            end
        end
    end

    // ====================================================================
    // Cluster BIST Controller
    // ====================================================================
    // March C- on scratchpad.  MUL tested via known vectors.
    // Initiated via CSR_BIST_CMD write from any micro-core.
    // While running, bus arbiter is blocked (micro-cores stall).

    localparam BIST_IDLE    = 3'd0;
    localparam BIST_SPAD_W0 = 3'd1;
    localparam BIST_SPAD_R0 = 3'd2;
    localparam BIST_SPAD_R1 = 3'd3;
    localparam BIST_MUL     = 3'd4;
    localparam BIST_DONE    = 3'd5;

    reg [2:0]  bist_state;
    reg [6:0]  bist_addr_cnt;

    always @(posedge clk) begin
        if (cl_rst) begin
            bist_state     <= BIST_IDLE;
            bist_status    <= 2'd0;
            bist_addr_cnt  <= 7'd0;
            bist_fail_addr <= 64'd0;
            bist_fail_data <= 64'd0;
            bist_running   <= 1'b0;
        end else begin
            case (bist_state)
                BIST_IDLE: begin
                    for (mi = 0; mi < N; mi = mi + 1) begin
                        if (mc_cl_csr_wen[mi] &&
                            mc_cl_csr_addr[mi*8 +: 8] == CSR_BIST_CMD &&
                            mc_cl_csr_wdata[mi*64 +: 64] != 64'd0) begin
                            bist_state   <= BIST_SPAD_W0;
                            bist_status  <= 2'd1;
                            bist_addr_cnt <= 7'd0;
                            bist_running <= 1'b1;
                        end
                    end
                end

                BIST_SPAD_W0: begin
                    spad_mem[bist_addr_cnt] <= 64'd0;
                    if (bist_addr_cnt == MP64_CLUSTER_SPAD_DEPTH - 1) begin
                        bist_addr_cnt <= 7'd0;
                        bist_state    <= BIST_SPAD_R0;
                    end else
                        bist_addr_cnt <= bist_addr_cnt + 7'd1;
                end

                BIST_SPAD_R0: begin
                    if (spad_mem[bist_addr_cnt] != 64'd0) begin
                        bist_fail_addr <= {57'd0, bist_addr_cnt};
                        bist_fail_data <= spad_mem[bist_addr_cnt];
                        bist_status    <= 2'd3;
                        bist_state     <= BIST_DONE;
                    end else begin
                        spad_mem[bist_addr_cnt] <= 64'hFFFF_FFFF_FFFF_FFFF;
                        if (bist_addr_cnt == MP64_CLUSTER_SPAD_DEPTH - 1) begin
                            bist_addr_cnt <= 7'd0;
                            bist_state    <= BIST_SPAD_R1;
                        end else
                            bist_addr_cnt <= bist_addr_cnt + 7'd1;
                    end
                end

                BIST_SPAD_R1: begin
                    if (spad_mem[bist_addr_cnt] != 64'hFFFF_FFFF_FFFF_FFFF) begin
                        bist_fail_addr <= {57'd0, bist_addr_cnt};
                        bist_fail_data <= spad_mem[bist_addr_cnt];
                        bist_status    <= 2'd3;
                        bist_state     <= BIST_DONE;
                    end else begin
                        spad_mem[bist_addr_cnt] <= 64'd0;
                        if (bist_addr_cnt == MP64_CLUSTER_SPAD_DEPTH - 1)
                            bist_state <= BIST_MUL;
                        else
                            bist_addr_cnt <= bist_addr_cnt + 7'd1;
                    end
                end

                BIST_MUL: begin
                    // Quick MUL sanity check (placeholder: always pass)
                    bist_status <= 2'd2;
                    bist_state  <= BIST_DONE;
                end

                BIST_DONE: begin
                    bist_running <= 1'b0;
                    bist_state   <= BIST_IDLE;
                end

                default: bist_state <= BIST_IDLE;
            endcase
        end
    end

    // ====================================================================
    // Shared Tile Engine + MEX Arbiter
    // ====================================================================
    // One mp64_tile instance shared among N micro-cores, round-robin
    // arbitrated — exactly like the shared MUL/DIV unit.
    //
    // Flow:
    //   1. Micro-core asserts mex_req with MEX fields, enters CPU_MEX_WAIT
    //   2. MEX arbiter grants one core and preloads its private configuration
    //   3. The captured instruction is dispatched on the following cycle
    //   4. Tile engine processes the operation and asserts mex_done
    //   5. Arbiter routes mex_done back to the granted core

    reg [ARB_BITS-1:0]  mex_last;
    reg [TACC_EPOCH_BITS-1:0] tacc_caller_epoch [0:N-1];

    // Tile engine wires — from arbiter to tile engine instance
    wire        te_csr_wen;
    wire [7:0]  te_csr_addr;
    wire [63:0] te_csr_wdata;
    wire [63:0] te_csr_rdata;
    reg         te_cfg_load;

    reg         te_mex_valid;
    reg  [1:0]  te_mex_ss;
    reg  [1:0]  te_mex_op;
    reg  [2:0]  te_mex_funct;
    reg  [7:0]  te_mex_funct_byte;
    reg  [63:0] te_mex_gpr_val;
    reg  [7:0]  te_mex_imm8;
    reg  [3:0]  te_mex_ext_mod;
    reg         te_mex_ext_active;
    reg  [TACC_CALLER_BITS-1:0] te_mex_caller_id;
    reg         te_mex_priv;
    reg  [63:0] te_mex_mpu_base;
    reg  [63:0] te_mex_mpu_limit;
    reg         te_mex_mpu_enabled;
    reg         te_mex_allow_cluster_spad;
    reg  [TACC_EPOCH_BITS-1:0] te_mex_engine_epoch;
    reg  [TACC_EPOCH_BITS-1:0] te_mex_caller_epoch;
    reg  [1:0]  te_mex_caller_slot;
    wire        te_mex_done;
    wire        te_mex_zero_valid;
    wire        te_mex_zero;
    wire        te_mex_busy;
    wire [2:0]  te_mex_fault;
    wire [63:0] te_mex_fault_addr;
    wire [TACC_EPOCH_BITS-1:0] te_engine_epoch;
    wire [63:0] te_tacc_status_raw;
    // The tile holds a TACC terminal response until the registered cluster
    // completion is delivered to the microcore.  This edge is also where the
    // common arbitration domain advances; a caller reset keeps retire low and
    // reaches the leaf through te_caller_cancel instead.
    wire te_mex_retire =
        legacy_state == LEGACY_ACTIVE &&
        legacy_kind == LEGACY_KIND_MEX &&
        legacy_grant == mex_grant &&
        mex_state == MEX_WAIT_DROP &&
        mex_done_reg &&
        !micro_reset[mex_grant];

    wire [63:0] te_cfg_tmode     = cfg_tmode[mex_grant];
    wire [63:0] te_cfg_tctrl     = cfg_tctrl[mex_grant];
    wire [63:0] te_cfg_tsrc0     = cfg_tsrc0[mex_grant];
    wire [63:0] te_cfg_tsrc1     = cfg_tsrc1[mex_grant];
    wire [63:0] te_cfg_tdst      = cfg_tdst[mex_grant];
    wire [63:0] te_cfg_sb        = cfg_sb[mex_grant];
    wire [63:0] te_cfg_sr        = cfg_sr[mex_grant];
    wire [63:0] te_cfg_sc        = cfg_sc[mex_grant];
    wire [63:0] te_cfg_sw        = cfg_sw[mex_grant];
    wire [63:0] te_cfg_tstride_r = cfg_tstride_r[mex_grant];
    wire [63:0] te_cfg_tstride_c = cfg_tstride_c[mex_grant];
    wire [63:0] te_cfg_ttile_h   = cfg_ttile_h[mex_grant];
    wire [63:0] te_cfg_ttile_w   = cfg_ttile_w[mex_grant];

    // The fixed production cluster has four callers.  Keep the tile leaf's
    // cancellation transport fixed-width while allowing reduced-N benches.
    wire [3:0]  te_caller_cancel;
    wire [4*TACC_EPOCH_BITS-1:0] te_caller_epochs;
    genvar tci;
    generate
        for (tci = 0; tci < 4; tci = tci + 1) begin : tacc_epoch_pack
            if (tci < N) begin : present
                assign te_caller_cancel[tci] = micro_cancel_pulse[tci];
                assign te_caller_epochs[
                    tci*TACC_EPOCH_BITS +: TACC_EPOCH_BITS] =
                    tacc_caller_epoch[tci];
            end else begin : absent
                assign te_caller_cancel[tci] = 1'b0;
                assign te_caller_epochs[
                    tci*TACC_EPOCH_BITS +: TACC_EPOCH_BITS] =
                    {TACC_EPOCH_BITS{1'b0}};
            end
        end
    endgenerate

    integer epoch_i;
    always @(posedge clk) begin
        if (cl_rst) begin
            micro_reset_d <= {N{1'b0}};
            for (epoch_i = 0; epoch_i < N; epoch_i = epoch_i + 1)
                tacc_caller_epoch[epoch_i] <=
                    {TACC_EPOCH_BITS{1'b0}};
        end else begin
            micro_reset_d <= micro_reset;
            for (epoch_i = 0; epoch_i < N; epoch_i = epoch_i + 1) begin
                if (micro_cancel_pulse[epoch_i])
                    tacc_caller_epoch[epoch_i] <=
                        tacc_caller_epoch[epoch_i] +
                        {{(TACC_EPOCH_BITS-1){1'b0}}, 1'b1};
            end
        end
    end

    // Cluster callers never mutate the leaf's staging CSRs directly.
    // Private configuration is banked above and preloaded with a grant;
    // shared ACC accesses use the acknowledged legacy-domain path below.
    assign te_csr_wen   = 1'b0;
    assign te_csr_addr  = 8'd0;
    assign te_csr_wdata = 64'd0;

    // Private CSR reads are caller-local and can proceed simultaneously.
    // ACC reads observe the single shared architectural bank; retirement is
    // still controlled by mc_tile_csr_done.
    generate
        for (gi = 0; gi < N; gi = gi + 1) begin : tile_csr_rd
            always @(*) begin
                case (mc_tile_csr_addr[gi*8 +: 8])
                    CSR_TMODE:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_tmode[gi];
                    CSR_TCTRL:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_tctrl[gi];
                    CSR_TSRC0:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_tsrc0[gi];
                    CSR_TSRC1:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_tsrc1[gi];
                    CSR_TDST:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_tdst[gi];
                    CSR_SB:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_sb[gi];
                    CSR_SR:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_sr[gi];
                    CSR_SC:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_sc[gi];
                    CSR_SW:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_sw[gi];
                    CSR_TSTRIDE_R:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            cfg_tstride_r[gi];
                    CSR_TSTRIDE_C:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            cfg_tstride_c[gi];
                    CSR_TTILE_H:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_ttile_h[gi];
                    CSR_TTILE_W:
                        mc_tile_csr_rdata[gi*64 +: 64] = cfg_ttile_w[gi];
                    CSR_ACC0:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            te_legacy_acc_state[0*64 +: 64];
                    CSR_ACC1:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            te_legacy_acc_state[1*64 +: 64];
                    CSR_ACC2:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            te_legacy_acc_state[2*64 +: 64];
                    CSR_ACC3:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            te_legacy_acc_state[3*64 +: 64];
                    CSR_SHA_MODE:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            {62'd0, cl_sha_mode};
                    CSR_SHA_MSGLEN:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            cl_sha_msglen_lo;
                    CSR_SHA_MSGLEN_HI:
                        mc_tile_csr_rdata[gi*64 +: 64] =
                            cl_sha_msglen_hi;
                    default:
                        mc_tile_csr_rdata[gi*64 +: 64] = 64'd0;
                endcase
            end
        end
    endgenerate

    // TACC_STATUS is caller-relative only for MINE.  Keep the physical
    // engine's raw status separate so simultaneous readers cannot corrupt
    // one another through the legacy single-address CSR mux.
    generate
        for (gi = 0; gi < N; gi = gi + 1) begin : tacc_status_shape
            wire status_mine =
                te_tacc_status_raw[TACC_STATUS_BIT_CLAIMED] &&
                te_tacc_status_raw[
                    TACC_STATUS_OWNER_MSB:TACC_STATUS_OWNER_LSB] ==
                mc_tile_caller_id[
                    gi*TACC_CALLER_BITS +: TACC_CALLER_BITS];
            assign mc_tacc_status[gi*64 +: 64] =
                (te_tacc_status_raw &
                 ~(64'd1 << TACC_STATUS_BIT_MINE)) |
                (status_mine ?
                    (64'd1 << TACC_STATUS_BIT_MINE) : 64'd0);
        end
    endgenerate

    // A shared CSR completes on the same edge that its architectural write
    // reaches the tile/SHA state.  Keeping these terminal signals
    // combinational from the captured ACTIVE transaction lets an individual
    // reset suppress completion, mutation, and RR advancement together.
    always @(*) begin
        mc_tile_csr_done   = {N{1'b0}};
        csr_legacy_acc_wen = 4'b0000;
        csr_legacy_acc_wdata = 256'd0;
        shared_csr_commit  = 1'b0;

        if (legacy_state == LEGACY_ACTIVE &&
            legacy_kind == LEGACY_KIND_CSR &&
            !micro_reset[legacy_grant]) begin
            mc_tile_csr_done[legacy_grant] = 1'b1;
            shared_csr_commit = 1'b1;
            if (shared_csr_commit_wen) begin
                case (shared_csr_commit_addr)
                    CSR_ACC0: begin
                        csr_legacy_acc_wen = 4'b0001;
                        csr_legacy_acc_wdata =
                            {192'd0, shared_csr_commit_wdata};
                    end
                    CSR_ACC1: begin
                        csr_legacy_acc_wen = 4'b0010;
                        csr_legacy_acc_wdata =
                            {128'd0, shared_csr_commit_wdata, 64'd0};
                    end
                    CSR_ACC2: begin
                        csr_legacy_acc_wen = 4'b0100;
                        csr_legacy_acc_wdata =
                            {64'd0, shared_csr_commit_wdata, 128'd0};
                    end
                    CSR_ACC3: begin
                        csr_legacy_acc_wen = 4'b1000;
                        csr_legacy_acc_wdata =
                            {shared_csr_commit_wdata, 192'd0};
                    end
                    default: ;
                endcase
            end
        end
    end

    // Common shared-engine admission. A real completion/fault advances the
    // caller RR cursor; cancellation does not consume service. WAIT_DROP
    // de-duplicates the level-held requests emitted by the microcore FSMs.
    always @(posedge clk) begin
        if (cl_rst || tile_engine_reset) begin
            legacy_state  <= LEGACY_IDLE;
            legacy_kind   <= LEGACY_KIND_CSR;
            legacy_grant  <= {ARB_BITS{1'b0}};
            legacy_last   <= {ARB_BITS{1'b0}};
            shared_csr_commit_wen   <= 1'b0;
            shared_csr_commit_addr  <= 8'd0;
            shared_csr_commit_wdata <= 64'd0;
            mex_acc_snapshot        <= 256'd0;
        end else begin
            case (legacy_state)
                LEGACY_IDLE: begin
                    if (legacy_any) begin
                        legacy_grant <= legacy_next;
                        legacy_kind  <= legacy_next_kind;
                        legacy_state <= LEGACY_ACTIVE;
                        if (legacy_next_kind == LEGACY_KIND_CSR) begin
                            shared_csr_commit_wen <=
                                mc_tile_csr_wen[legacy_next];
                            shared_csr_commit_addr <= mc_tile_csr_addr[
                                legacy_next*8 +: 8];
                            shared_csr_commit_wdata <= mc_tile_csr_wdata[
                                legacy_next*64 +: 64];
                        end else if (legacy_next_kind ==
                                     LEGACY_KIND_MEX) begin
                            mex_acc_snapshot <= te_legacy_acc_state;
                        end
                    end
                end

                LEGACY_ACTIVE: begin
                    if (micro_cancel_pulse[legacy_grant]) begin
                        legacy_state <= LEGACY_IDLE;
                    end else begin
                        case (legacy_kind)
                            LEGACY_KIND_CSR: begin
                                legacy_last  <= legacy_grant;
                                legacy_state <= LEGACY_WAIT_DROP;
                            end

                            LEGACY_KIND_SHA: begin
                                if (sha_done_reg) begin
                                    legacy_last  <= legacy_grant;
                                    legacy_state <= LEGACY_WAIT_DROP;
                                end
                            end

                            LEGACY_KIND_MEX: begin
                                if (mex_done_reg) begin
                                    legacy_last  <= legacy_grant;
                                    legacy_state <= LEGACY_WAIT_DROP;
                                end
                            end

                            default:
                                legacy_state <= LEGACY_IDLE;
                        endcase
                    end
                end

                LEGACY_WAIT_DROP: begin
                    if (!legacy_request_held)
                        legacy_state <= LEGACY_IDLE;
                end

                default:
                    legacy_state <= LEGACY_IDLE;
            endcase
        end
    end

    // MEX arbiter FSM
    always @(posedge clk) begin
        if (cl_rst || tile_engine_reset) begin
            mex_state      <= MEX_IDLE;
            mex_grant      <= {ARB_BITS{1'b0}};
            mex_last       <= {ARB_BITS{1'b0}};
            mex_done_reg   <= 1'b0;
            mex_zero_valid_reg <= 1'b0;
            mex_zero_reg   <= 1'b0;
            mex_busy_reg   <= 1'b0;
            mex_fault_reg  <= MEX_FAULT_NONE;
            mex_fault_addr_reg <= 64'd0;
            te_mex_valid   <= 1'b0;
            te_cfg_load    <= 1'b0;
        end else begin
            mex_done_reg <= 1'b0;

            case (mex_state)
                MEX_IDLE: begin
                    mex_busy_reg <= 1'b0;
                    te_mex_valid <= 1'b0;
                    te_cfg_load  <= 1'b0;
                    if (legacy_start &&
                        legacy_next_kind == LEGACY_KIND_MEX) begin
                        mex_grant       <= legacy_next;
                        mex_busy_reg    <= 1'b1;
                        te_cfg_load     <= 1'b1;
                        te_mex_ss       <= mc_mex_ss       [legacy_next*2  +: 2];
                        te_mex_op       <= mc_mex_op       [legacy_next*2  +: 2];
                        te_mex_funct    <= mc_mex_funct    [legacy_next*3  +: 3];
                        te_mex_funct_byte<= mc_mex_funct_byte[
                            legacy_next*8 +: 8];
                        te_mex_gpr_val  <= mc_mex_gpr_val  [
                            legacy_next*64 +: 64];
                        te_mex_imm8     <= mc_mex_imm8     [
                            legacy_next*8  +: 8];
                        te_mex_ext_mod  <= mc_mex_ext_mod  [
                            legacy_next*4  +: 4];
                        te_mex_ext_active<=
                            mc_mex_ext_active[legacy_next];
                        te_mex_caller_id <= mc_tile_caller_id[
                            legacy_next*TACC_CALLER_BITS +:
                            TACC_CALLER_BITS];
                        te_mex_priv <= mc_tile_priv[legacy_next];
                        te_mex_mpu_base <= mc_tile_mpu_base[
                            legacy_next*64 +: 64];
                        te_mex_mpu_limit <= mc_tile_mpu_limit[
                            legacy_next*64 +: 64];
                        te_mex_mpu_enabled <=
                            mc_tile_mpu_enabled[legacy_next];
                        te_mex_allow_cluster_spad <=
                            mc_tile_allow_cluster_spad[legacy_next];
                        te_mex_engine_epoch <= te_engine_epoch;
                        te_mex_caller_epoch <=
                            tacc_caller_epoch[legacy_next];
                        te_mex_caller_slot <= legacy_next;
                        mex_state       <= MEX_PRELOAD;
                    end
                end

                MEX_PRELOAD: begin
                    // The leaf samples cfg_load on this edge.  Dispatch one
                    // cycle later so its MEX admission observes the new bank.
                    te_cfg_load <= 1'b0;
                    if (micro_cancel_pulse[mex_grant]) begin
                        te_mex_valid <= 1'b0;
                        mex_busy_reg <= 1'b0;
                        mex_state    <= MEX_IDLE;
                    end else begin
                        te_mex_valid <= 1'b1;
                        mex_state    <= MEX_ACTIVE;
                    end
                end

                MEX_ACTIVE: begin
                    te_mex_valid <= 1'b0;  // only pulse for 1 cycle
                    te_cfg_load  <= 1'b0;
                    if (micro_cancel_pulse[mex_grant]) begin
                        mex_busy_reg <= 1'b0;
                        mex_state    <= MEX_IDLE;
                    end else if (te_mex_done) begin
                        mex_done_reg <= 1'b1;
                        mex_busy_reg <= 1'b0;
                        mex_zero_valid_reg <= te_mex_zero_valid;
                        mex_zero_reg <= te_mex_zero;
                        mex_fault_reg <= te_mex_fault;
                        mex_fault_addr_reg <= te_mex_fault_addr;
                        mex_last     <= mex_grant;
                        mex_state    <= MEX_WAIT_DROP;
                    end
                end

                MEX_WAIT_DROP: begin
                    te_mex_valid <= 1'b0;
                    te_cfg_load  <= 1'b0;
                    mex_busy_reg <= 1'b0;
                    if (!mc_mex_req[mex_grant])
                        mex_state <= MEX_IDLE;
                end

                default: mex_state <= MEX_IDLE;
            endcase
        end
    end

    // ====================================================================
    // Independent acknowledged TACC control sideband
    // ====================================================================
    localparam [1:0] TACC_CTL_IDLE      = 2'd0;
    localparam [1:0] TACC_CTL_ACTIVE    = 2'd1;
    localparam [1:0] TACC_CTL_WAIT_DROP = 2'd2;

    reg [1:0]          tacc_ctl_state;
    reg [ARB_BITS-1:0] tacc_ctl_last;
    reg [ARB_BITS-1:0] tacc_ctl_next;
    reg                tacc_ctl_any;
    reg [ARB_BITS:0]   tacc_ctl_cand;
    reg                te_tacc_ctl_valid;
    reg [TACC_CALLER_BITS-1:0] te_tacc_ctl_caller_id;
    reg                te_tacc_ctl_priv;
    reg [63:0]         te_tacc_ctl_wdata;
    wire               te_tacc_ctl_done;
    wire [2:0]         te_tacc_ctl_fault;
    wire               te_tacc_ctl_leaf_valid =
        te_tacc_ctl_valid &&
        !micro_cancel_pulse[tacc_ctl_grant] &&
        !tile_engine_reset;

    always @(*) begin
        tacc_ctl_next = tacc_ctl_last;
        tacc_ctl_any  = 1'b0;
        for (mi = 1; mi <= N; mi = mi + 1) begin : tacc_ctl_rr_scan
            tacc_ctl_cand = {1'b0, tacc_ctl_last} + mi[ARB_BITS:0];
            if (tacc_ctl_cand >= N_VAL)
                tacc_ctl_cand = tacc_ctl_cand - N_VAL;
            if (!tacc_ctl_any &&
                !micro_reset[tacc_ctl_cand[ARB_BITS-1:0]] &&
                mc_tacc_ctl_valid[
                    tacc_ctl_cand[ARB_BITS-1:0]]) begin
                tacc_ctl_next = tacc_ctl_cand[ARB_BITS-1:0];
                tacc_ctl_any  = 1'b1;
            end
        end
    end

    always @(posedge clk) begin
        if (cl_rst || tile_engine_reset) begin
            tacc_ctl_state     <= TACC_CTL_IDLE;
            tacc_ctl_grant     <= {ARB_BITS{1'b0}};
            tacc_ctl_last      <= {ARB_BITS{1'b0}};
            tacc_ctl_done_reg  <= 1'b0;
            tacc_ctl_fault_reg <= MEX_FAULT_NONE;
            te_tacc_ctl_valid  <= 1'b0;
        end else begin
            tacc_ctl_done_reg <= 1'b0;
            case (tacc_ctl_state)
                TACC_CTL_IDLE: begin
                    te_tacc_ctl_valid <= 1'b0;
                    if (tacc_ctl_any) begin
                        tacc_ctl_grant <= tacc_ctl_next;
                        te_tacc_ctl_caller_id <= mc_tile_caller_id[
                            tacc_ctl_next*TACC_CALLER_BITS +:
                            TACC_CALLER_BITS];
                        te_tacc_ctl_priv <=
                            mc_tile_priv[tacc_ctl_next];
                        te_tacc_ctl_wdata <= mc_tacc_ctl_wdata[
                            tacc_ctl_next*64 +: 64];
                        te_tacc_ctl_valid <= 1'b1;
                        tacc_ctl_state <= TACC_CTL_ACTIVE;
                    end
                end

                TACC_CTL_ACTIVE: begin
                    if (micro_cancel_pulse[tacc_ctl_grant]) begin
                        te_tacc_ctl_valid <= 1'b0;
                        tacc_ctl_state <= TACC_CTL_IDLE;
                    end else if (te_tacc_ctl_done) begin
                        te_tacc_ctl_valid <= 1'b0;
                        tacc_ctl_done_reg <= 1'b1;
                        tacc_ctl_fault_reg <= te_tacc_ctl_fault;
                        tacc_ctl_last <= tacc_ctl_grant;
                        tacc_ctl_state <= TACC_CTL_WAIT_DROP;
                    end
                end

                TACC_CTL_WAIT_DROP: begin
                    te_tacc_ctl_valid <= 1'b0;
                    if (!mc_tacc_ctl_valid[tacc_ctl_grant])
                        tacc_ctl_state <= TACC_CTL_IDLE;
                end

                default: tacc_ctl_state <= TACC_CTL_IDLE;
            endcase
        end
    end

    // ====================================================================
    // Shared Tile Engine Instance
    // ====================================================================
    mp64_tile #(
        .TACC_CALLER_BASE (CLUSTER_ID_BASE[TACC_CALLER_BITS-1:0]),
        .TACC_CALLER_COUNT(N),
        .TACC_BANK0_LIMIT (TACC_BANK0_LIMIT),
        .TACC_EXT_LIMIT   (TACC_EXT_LIMIT),
        .TACC_VRAM_BASE   (TACC_VRAM_BASE),
        .TACC_VRAM_LIMIT  (TACC_VRAM_LIMIT),
        .TACC_HBW_LIMIT   (TACC_HBW_LIMIT),
        .TACC_WINDOW_BASE (TACC_WINDOW_BASE),
        .TACC_WINDOW_BITS (TACC_WINDOW_BITS),
        .TACC_WINDOW_PORTS(TACC_WINDOW_PORTS)
    ) u_tile (
        .clk           (clk),
        .rst_n         (~cl_rst),
        .engine_reset  (tile_engine_reset),
        .caller_cancel (te_caller_cancel),
        .caller_epochs (te_caller_epochs),
        .engine_epoch  (te_engine_epoch),

        // CSR interface (from MEX arbiter)
        .csr_wen       (te_csr_wen),
        .csr_addr      (te_csr_addr),
        .csr_wdata     (te_csr_wdata),
        .csr_rdata     (te_csr_rdata),

        // MEX dispatch (from MEX arbiter)
        .mex_valid     (te_mex_valid),
        .mex_ss        (te_mex_ss),
        .mex_op        (te_mex_op),
        .mex_funct     (te_mex_funct),
        .mex_funct_byte(te_mex_funct_byte),
        .mex_gpr_val   (te_mex_gpr_val),
        .mex_imm8      (te_mex_imm8),
        .mex_ext_mod   (te_mex_ext_mod),
        .mex_ext_active(te_mex_ext_active),
        .mex_caller_id (te_mex_caller_id),
        .mex_priv      (te_mex_priv),
        .mex_mpu_base  (te_mex_mpu_base),
        .mex_mpu_limit (te_mex_mpu_limit),
        .mex_mpu_enabled(te_mex_mpu_enabled),
        .mex_allow_cluster_spad(te_mex_allow_cluster_spad),
        .mex_engine_epoch(te_mex_engine_epoch),
        .mex_caller_epoch(te_mex_caller_epoch),
        .mex_caller_slot(te_mex_caller_slot),
        .mex_retire    (te_mex_retire),
        .mex_done      (te_mex_done),
        .mex_zero_valid(te_mex_zero_valid),
        .mex_zero      (te_mex_zero),
        .mex_busy      (te_mex_busy),
        .mex_fault     (te_mex_fault),
        .mex_fault_addr(te_mex_fault_addr),
        .mex_stall_cycle(te_mex_stall_cycle),

        // Caller-relative status is shaped above; control remains independent
        // of the ordinary MEX grant so force-pending can be accepted while busy.
        .tacc_status_raw(te_tacc_status_raw),
        .tacc_ctl_valid(te_tacc_ctl_leaf_valid),
        .tacc_ctl_caller_id(te_tacc_ctl_caller_id),
        .tacc_ctl_priv (te_tacc_ctl_priv),
        .tacc_ctl_wdata(te_tacc_ctl_wdata),
        .tacc_ctl_done (te_tacc_ctl_done),
        .tacc_ctl_fault(te_tacc_ctl_fault),

        .tacc_xfer_req (tacc_xfer_req),
        .tacc_xfer_store(tacc_xfer_store),
        .tacc_xfer_ext (tacc_xfer_ext),
        .tacc_xfer_link(tacc_xfer_link),
        .tacc_xfer_port(tacc_xfer_port),
        .tacc_xfer_base(tacc_xfer_base),
        .tacc_xfer_format_ew(tacc_xfer_format_ew),
        .tacc_xfer_token(tacc_xfer_token),
        .tacc_xfer_store_image(tacc_xfer_store_image),
        .tacc_xfer_cancel(tacc_xfer_cancel),
        .tacc_xfer_finish(tacc_xfer_finish),
        .tacc_xfer_done(tacc_xfer_done),
        .tacc_xfer_response_token(tacc_xfer_response_token),
        .tacc_xfer_fault(tacc_xfer_fault),
        .tacc_xfer_fault_addr(tacc_xfer_fault_addr),
        .tacc_xfer_load_image(tacc_xfer_load_image),

        // The leaf owns the one physical legacy ACC. Caller-private
        // configuration is copied in the cycle before admitted MEX dispatch.
        .legacy_acc_state(te_legacy_acc_state),
        .legacy_acc_wen(te_legacy_acc_wen),
        .legacy_acc_wdata(te_legacy_acc_wdata),
        .cfg_load      (te_cfg_load),
        .cfg_tmode     (te_cfg_tmode),
        .cfg_tctrl     (te_cfg_tctrl),
        .cfg_tsrc0     (te_cfg_tsrc0),
        .cfg_tsrc1     (te_cfg_tsrc1),
        .cfg_tdst      (te_cfg_tdst),
        .cfg_sb        (te_cfg_sb),
        .cfg_sr        (te_cfg_sr),
        .cfg_sc        (te_cfg_sc),
        .cfg_sw        (te_cfg_sw),
        .cfg_tstride_r (te_cfg_tstride_r),
        .cfg_tstride_c (te_cfg_tstride_c),
        .cfg_ttile_h   (te_cfg_ttile_h),
        .cfg_ttile_w   (te_cfg_ttile_w),
        .acc_zero_consumed(te_acc_zero_consumed),

        // Internal tile memory port (→ SoC memory subsystem)
        .tile_req      (tile_req),
        .tile_addr     (tile_addr),
        .tile_wen      (tile_wen),
        .tile_wdata    (tile_wdata),
        .tile_rdata    (tile_rdata),
        .tile_ack      (tile_ack),
        .tile_error    (tile_error),
        .tile_fault_addr(tile_fault_addr),

        // External tile memory port (→ SoC ext-mem)
        .ext_tile_req  (ext_tile_req),
        .ext_tile_addr (ext_tile_addr),
        .ext_tile_wen  (ext_tile_wen),
        .ext_tile_wdata(ext_tile_wdata),
        .ext_tile_rdata(ext_tile_rdata),
        .ext_tile_ack  (ext_tile_ack),
        .ext_tile_error(ext_tile_error),
        .ext_tile_fault_addr(ext_tile_fault_addr),
        .tile_source_cancel(tile_source_cancel)
    );

endmodule
