// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_cpu_micro.v — Smoke tests for mp64_cpu_micro (micro-core)
// ============================================================================
//
// Runs the micro-core against small test programs loaded into a simple
// 1-cycle-latency memory model.  Verifies:
//   1. Basic execution: NOP, HALT, LDI, INC, DEC
//   2. ALU register-register: ADD, SUB, CMP + flags
//   3. Memory load/store: STR, LDN
//   4. Branch: BR with condition
//   5. MULDIV trap: MUL triggers illegal opcode exception
//   6. MEX trap: tile instruction triggers illegal opcode exception
//   7. CSR: read CPUID returns micro-core identifier
//   8. Shared ACC CSRs: held request and acknowledged read/write completion
//   ...
//   RTI and RET.L: whole return addresses after other loads
//   REX: the R16-R31 program of gen_micro_rex_program.py, compared with
//        the emulator microcore's registers, selectors, FLAGS and memory
//

`timescale 1ns / 1ps
`include "mp64_pkg.vh"

module tb_cpu_micro;


    // ========================================================================
    // Clock / Reset
    // ========================================================================
    reg clk, rst_n;
    initial clk = 0;
    always #5 clk = ~clk;  // 100 MHz

    // ========================================================================
    // Simple 1-cycle-latency memory model (8 KiB, byte-addressable)
    // ========================================================================
    reg [7:0] mem [0:8191];

    wire        bus_valid;
    wire [63:0] bus_addr;
    wire [63:0] bus_wdata;
    wire        bus_wen;
    wire [1:0]  bus_size;
    reg  [63:0] bus_rdata;
    reg         bus_ready;
    reg         bus_error;
    reg         bus_fault_enable;
    reg  [63:0] bus_fault_addr;
    reg         bus_fault_wen;
    reg         bus_fault_once;    // the injected fault answers one access
    reg         irq_ipi;

    // Respond between CPU sampling edges so each ready pulse acknowledges
    // exactly one held request, including back-to-back trap-frame accesses.
    always @(negedge clk) begin
        bus_ready <= 1'b0;
        bus_rdata <= 64'd0;
        bus_error <= 1'b0;
        if (bus_valid) begin
            bus_ready <= 1'b1;
            if (bus_fault_enable && bus_addr == bus_fault_addr &&
                bus_wen == bus_fault_wen) begin
                bus_rdata <= 64'hDEAD_DEAD_DEAD_DEAD;
                bus_error <= 1'b1;
                if (bus_fault_once)
                    bus_fault_enable <= 1'b0;
            end else if (bus_wen) begin
                case (bus_size)
                    BUS_BYTE:  mem[bus_addr[12:0]] <= bus_wdata[7:0];
                    BUS_HALF: begin
                        mem[bus_addr[12:0]]   <= bus_wdata[7:0];
                        mem[bus_addr[12:0]+1] <= bus_wdata[15:8];
                    end
                    BUS_WORD: begin
                        mem[bus_addr[12:0]]   <= bus_wdata[7:0];
                        mem[bus_addr[12:0]+1] <= bus_wdata[15:8];
                        mem[bus_addr[12:0]+2] <= bus_wdata[23:16];
                        mem[bus_addr[12:0]+3] <= bus_wdata[31:24];
                    end
                    BUS_DWORD: begin
                        mem[bus_addr[12:0]]   <= bus_wdata[7:0];
                        mem[bus_addr[12:0]+1] <= bus_wdata[15:8];
                        mem[bus_addr[12:0]+2] <= bus_wdata[23:16];
                        mem[bus_addr[12:0]+3] <= bus_wdata[31:24];
                        mem[bus_addr[12:0]+4] <= bus_wdata[39:32];
                        mem[bus_addr[12:0]+5] <= bus_wdata[47:40];
                        mem[bus_addr[12:0]+6] <= bus_wdata[55:48];
                        mem[bus_addr[12:0]+7] <= bus_wdata[63:56];
                    end
                endcase
            end else begin
                case (bus_size)
                    BUS_BYTE:
                        bus_rdata <= {56'd0, mem[bus_addr[12:0]]};
                    BUS_HALF:
                        bus_rdata <= {48'd0, mem[bus_addr[12:0]+1],
                                             mem[bus_addr[12:0]]};
                    BUS_WORD:
                        bus_rdata <= {32'd0, mem[bus_addr[12:0]+3],
                                             mem[bus_addr[12:0]+2],
                                             mem[bus_addr[12:0]+1],
                                             mem[bus_addr[12:0]]};
                    BUS_DWORD:
                        bus_rdata <= {mem[bus_addr[12:0]+7],
                                      mem[bus_addr[12:0]+6],
                                      mem[bus_addr[12:0]+5],
                                      mem[bus_addr[12:0]+4],
                                      mem[bus_addr[12:0]+3],
                                      mem[bus_addr[12:0]+2],
                                      mem[bus_addr[12:0]+1],
                                      mem[bus_addr[12:0]]};
                endcase
            end
        end
    end

    // ========================================================================
    // DUT — Micro-core CPU
    // ========================================================================
    wire        mul_req;
    wire [3:0]  mul_op;
    wire [63:0] mul_a, mul_b;
    wire        crc_req;
    wire [3:0]  crc_op;
    wire [63:0] crc_rs_val;
    wire [7:0]  crc_imm8;
    wire [7:0]  cl_csr_addr;
    wire        cl_csr_wen;
    wire [63:0] cl_csr_wdata;
    wire        mex_req;
    wire [1:0]  mex_ss;
    wire [1:0]  mex_op;
    wire [2:0]  mex_funct;
    wire [7:0]  mex_funct_byte;
    wire [63:0] mex_gpr_val;
    wire [7:0]  mex_imm8;
    wire [3:0]  mex_ext_mod;
    wire        mex_ext_active;
    reg         mex_done;
    reg         mex_busy;
    reg  [2:0]  mex_fault;
    reg  [63:0] mex_fault_addr;
    reg         mex_stall_cycle;
    reg  [2:0]  next_mex_fault;
    reg  [63:0] next_mex_fault_addr;
    reg         mex_ack_enable;
    reg         mex_zero_valid_r;
    reg         mex_zero_r;
    reg         next_mex_zero_valid;
    reg         next_mex_zero;
    reg  [2:0]  captured_mex_funct;
    reg  [7:0]  captured_mex_imm8;
    reg  [63:0] tacc_status;
    wire        tacc_ctl_valid;
    wire [63:0] tacc_ctl_wdata;
    reg         tacc_ctl_done;
    reg  [2:0]  tacc_ctl_fault;
    reg  [2:0]  next_tacc_ctl_fault;
    reg         tacc_ctl_ack_enable;
    wire        tacc_priv_fault;
    wire        tile_csr_req;
    wire        tile_csr_wen;
    wire [7:0]  tile_csr_addr;
    wire [63:0] tile_csr_wdata;
    reg  [63:0] tile_csr_rdata;
    reg         tile_csr_done;
    reg         tile_csr_ack_enable;
    integer     tile_csr_delay_cycles;
    integer     tile_csr_countdown;
    reg         tile_csr_seen;
    reg         tile_csr_seen_wen;
    reg  [7:0]  tile_csr_seen_addr;
    reg  [63:0] tile_csr_seen_wdata;
    reg  [63:0] tile_acc [0:3];
    reg  [1:0]  tile_sha_mode;
    reg         cl_priv_level;
    integer     mex_dispatch_count;
    integer     tacc_ctl_dispatch_count;
    integer     tacc_priv_fault_count;
    integer     tile_csr_dispatch_count;
    integer     tile_csr_write_count;
    integer     tile_csr_read_count;
    integer     tile_csr_hold_cycles;
    integer     tile_csr_hold_errors;

    always @(*) begin
        case (tile_csr_addr)
            CSR_ACC0: tile_csr_rdata = tile_acc[0];
            CSR_ACC1: tile_csr_rdata = tile_acc[1];
            CSR_ACC2: tile_csr_rdata = tile_acc[2];
            CSR_ACC3: tile_csr_rdata = tile_acc[3];
            CSR_SHA_MODE: tile_csr_rdata = {62'd0, tile_sha_mode};
            default:  tile_csr_rdata = 64'd0;
        endcase
    end

    always @(negedge clk) begin
        mex_done <= 1'b0;
        tacc_ctl_done <= 1'b0;
        tile_csr_done <= 1'b0;
        if (mex_req && mex_ack_enable) begin
            mex_dispatch_count = mex_dispatch_count + 1;
            captured_mex_funct = mex_funct;
            captured_mex_imm8 = mex_imm8;
            mex_fault <= next_mex_fault;
            mex_fault_addr <= next_mex_fault_addr;
            mex_zero_valid_r <= next_mex_zero_valid;
            mex_zero_r <= next_mex_zero;
            mex_done <= 1'b1;
        end
        if (tacc_ctl_valid && tacc_ctl_ack_enable) begin
            tacc_ctl_dispatch_count = tacc_ctl_dispatch_count + 1;
            tacc_ctl_fault <= next_tacc_ctl_fault;
            tacc_ctl_done <= 1'b1;
        end
        if (tacc_priv_fault)
            tacc_priv_fault_count = tacc_priv_fault_count + 1;

        // A shared-ACC transaction may remain pending for an arbitrary
        // number of cycles.  Capture its first presentation, verify every
        // held cycle, and acknowledge it only after the configured delay.
        if (!rst_n || !tile_csr_req) begin
            tile_csr_seen <= 1'b0;
            tile_csr_countdown = 0;
        end else if (!tile_csr_seen) begin
            tile_csr_seen       <= 1'b1;
            tile_csr_seen_wen   <= tile_csr_wen;
            tile_csr_seen_addr  <= tile_csr_addr;
            tile_csr_seen_wdata <= tile_csr_wdata;
            tile_csr_countdown = tile_csr_delay_cycles;
            tile_csr_dispatch_count = tile_csr_dispatch_count + 1;
        end else begin
            tile_csr_hold_cycles = tile_csr_hold_cycles + 1;
            if (tile_csr_wen !== tile_csr_seen_wen ||
                tile_csr_addr !== tile_csr_seen_addr ||
                tile_csr_wdata !== tile_csr_seen_wdata) begin
                $display("FAIL tile CSR changed while held: wen=%b/%b addr=%h/%h data=%h/%h",
                         tile_csr_wen, tile_csr_seen_wen,
                         tile_csr_addr, tile_csr_seen_addr,
                         tile_csr_wdata, tile_csr_seen_wdata);
                tile_csr_hold_errors = tile_csr_hold_errors + 1;
            end
            if (tile_csr_ack_enable) begin
                if (tile_csr_countdown > 0) begin
                    tile_csr_countdown = tile_csr_countdown - 1;
                end else begin
                    if (tile_csr_wen) begin
                        case (tile_csr_addr)
                            CSR_ACC0: tile_acc[0] <= tile_csr_wdata;
                            CSR_ACC1: tile_acc[1] <= tile_csr_wdata;
                            CSR_ACC2: tile_acc[2] <= tile_csr_wdata;
                            CSR_ACC3: tile_acc[3] <= tile_csr_wdata;
                            CSR_SHA_MODE:
                                tile_sha_mode <= tile_csr_wdata[1:0];
                        endcase
                        tile_csr_write_count = tile_csr_write_count + 1;
                    end else begin
                        tile_csr_read_count = tile_csr_read_count + 1;
                    end
                    tile_csr_done <= 1'b1;
                end
            end
        end
    end

    mp64_cpu_micro u_cpu (
        .clk       (clk),
        .rst       (~rst_n),
        .core_id   ({MP64_CORE_ID_BITS{1'b0}}),
        .bus_valid (bus_valid),
        .bus_addr  (bus_addr),
        .bus_wdata (bus_wdata),
        .bus_wen   (bus_wen),
        .bus_size  (bus_size),
        .bus_rdata (bus_rdata),
        .bus_ready (bus_ready),
        .bus_error (bus_error),
        .mpu_fault (1'b0),
        .irq_timer (1'b0),
        .irq_ipi   (irq_ipi),
        .ef_flags  (4'd0),
        .mul_req   (mul_req),
        .mul_op    (mul_op),
        .mul_a     (mul_a),
        .mul_b     (mul_b),
        .mul_result(128'd0),
        .mul_done  (1'b0),
        .fp_req    (),
        .fp_op     (),
        .fp_a      (),
        .fp_b      (),
        .fp_c      (),
        .fp_rm     (),
        .fp_result (64'd0),
        .fp_write  (1'b0),
        .fp_flags  (5'd0),
        .fp_cmp    (4'd0),
        .fp_done   (1'b0),
        .crc_req   (crc_req),
        .crc_op    (crc_op),
        .crc_rs_val(crc_rs_val),
        .crc_imm8  (crc_imm8),
        .crc_result(64'h0123_4567_89AB_CDEF),
        .crc_done  (crc_req),
        .crc_rd_we_in(crc_req && crc_op == ISA_CRC_FINRAW),
        .mex_req   (mex_req),
        .mex_ss    (mex_ss),
        .mex_op    (mex_op),
        .mex_funct (mex_funct),
        .mex_funct_byte(mex_funct_byte),
        .mex_gpr_val(mex_gpr_val),
        .mex_imm8  (mex_imm8),
        .mex_ext_mod(mex_ext_mod),
        .mex_ext_active(mex_ext_active),
        .mex_done  (mex_done),
        .mex_zero_valid(mex_zero_valid_r),
        .mex_zero(mex_zero_r),
        .mex_busy  (mex_busy),
        .mex_fault (mex_fault),
        .mex_fault_addr(mex_fault_addr),
        .mex_stall_cycle(mex_stall_cycle),
        .tile_caller_id(),
        .tile_priv (),
        .tile_mpu_base(),
        .tile_mpu_limit(),
        .tile_mpu_enabled(),
        .tile_allow_cluster_spad(),
        .tacc_status(tacc_status),
        .tacc_ctl_valid(tacc_ctl_valid),
        .tacc_ctl_wdata(tacc_ctl_wdata),
        .tacc_ctl_done(tacc_ctl_done),
        .tacc_ctl_fault(tacc_ctl_fault),
        .tacc_priv_fault(tacc_priv_fault),
        .tile_csr_wen(tile_csr_wen),
        .tile_csr_addr(tile_csr_addr),
        .tile_csr_wdata(tile_csr_wdata),
        .tile_csr_rdata(tile_csr_rdata),
        .tile_csr_req(tile_csr_req),
        .tile_csr_done(tile_csr_done),
        .cl_csr_addr  (cl_csr_addr),
        .cl_csr_wen   (cl_csr_wen),
        .cl_csr_wdata (cl_csr_wdata),
        .cl_csr_rdata (64'd0),
        .cl_ivt_base  (64'h100),
        .cl_priv_level(cl_priv_level),
        .cl_mpu_base  (64'd0),
        .cl_mpu_limit (64'd0)
    );

    // ========================================================================
    // Test infrastructure
    // ========================================================================
    integer pass, fail, timeout;
    integer i;

    task clear_mem;
        integer j;
        begin
            for (j = 0; j < 8192; j = j + 1)
                mem[j] = 8'h00;
        end
    endtask

    task reset_cpu;
        begin
            rst_n = 0;
            repeat (4) @(posedge clk);
            rst_n = 1;
        end
    endtask

    // Wait for CPU to reach HALT state (state 7)
    task wait_halt;
        input integer max_cycles;
        integer cyc;
        begin
            timeout = 0;
            for (cyc = 0; cyc < max_cycles; cyc = cyc + 1) begin
                @(posedge clk);
                if (u_cpu.cpu_state == 4'd7) begin  // CPU_HALT
                    timeout = 0;
                    cyc = max_cycles; // break
                end
            end
            if (u_cpu.cpu_state != 4'd7) begin
                $display("  TIMEOUT: CPU did not halt within %0d cycles", max_cycles);
                timeout = 1;
                $fatal(1, "micro-CPU did not halt within %0d cycles",
                       max_cycles);
            end
        end
    endtask

    task check_reg;
        input [4:0]  rn;
        input [63:0] expected;
        input [255:0] name;
        begin
            if (u_cpu.R[rn] !== expected) begin
                $display("FAIL %0s: R%0d=%h expected=%h", name, rn, u_cpu.R[rn], expected);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
    end
    endtask

    task check64_value;
        input [63:0] got;
        input [63:0] expected;
        input [255:0] name;
        begin
            if (got !== expected) begin
                $display("FAIL %0s: got=%h expected=%h",
                         name, got, expected);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
        end
    endtask

    task install_vector;
        input [7:0] vector;
        input [7:0] target;
        integer vector_base;
        integer vector_i;
        begin
            vector_base = 16'h100 + vector * 8;
            for (vector_i = 0; vector_i < 8; vector_i = vector_i + 1)
                mem[vector_base+vector_i] = 8'd0;
            mem[vector_base] = target;
        end
    endtask

    // Run a program at address 0 that ends in HALT and report its end PC.
    task run_mex_program;
        input integer max_cycles;
        begin
            next_mex_fault = MEX_FAULT_NONE;
            next_mex_fault_addr = 64'd0;
            mex_dispatch_count = 0;
            reset_cpu;
            wait_halt(max_cycles);
        end
    endtask

    task run_mex_fault_case;
        input [2:0] fault_code;
        input [7:0] expected_vector;
        input [63:0] faulting_addr;
        input [63:0] expected_trap_addr;
        begin
            clear_mem;
            mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
            mem[3] = 8'hE0; mem[4] = 8'h00;
            mem[5] = 8'h02;
            install_vector(expected_vector, 8'h40);
            mem[8'h40] = 8'h02;
            next_mex_fault = fault_code;
            next_mex_fault_addr = faulting_addr;
            mex_dispatch_count = 0;
            cl_priv_level = 1'b0;
            reset_cpu;
            @(negedge clk);
            u_cpu.trap_addr = 64'hCAFE_BABE_DEAD_BEEF;
            wait_halt(2000);
            check64_value(mex_dispatch_count, 64'd1,
                          "MEX fault emits one request");
            check64_value(u_cpu.ivec_id, expected_vector,
                          "MEX fault vector");
            check64_value(u_cpu.trap_addr, expected_trap_addr,
                          "MEX fault TRAP_ADDR");
            check_mem_qword_le(13'h070, 64'd5,
                               "MEX fault saved end PC");
            check64_value(u_cpu.perf_tileops, 64'd0,
                          "faulting MEX does not retire");
        end
    endtask

    task check_flag_bit;
        input        actual;
        input        expected;
        input [255:0] name;
        begin
            if (actual !== expected) begin
                $display("FAIL %0s: flag=%b expected=%b", name, actual, expected);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
        end
    endtask

    task check_mem_qword_le;
        input [12:0]  addr;
        input [63:0]  expected;
        input [255:0] name;
        reg [63:0] actual;
        begin
            actual = {mem[addr+7], mem[addr+6], mem[addr+5], mem[addr+4],
                      mem[addr+3], mem[addr+2], mem[addr+1], mem[addr]};
            if (actual !== expected) begin
                $display("FAIL %0s: mem[%h]=%h expected=%h",
                         name, addr, actual, expected);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
        end
    endtask

    // R16-R31 program (gen_micro_rex_program.py): R0-R31, FLAGS, PSEL, XSEL,
    // SPSEL, FPCSR, then the 512 qwords of memory the program leaves, all
    // from the emulator's Python microcore.
    localparam integer REX_STATE_WORDS = 37 + 512;
    reg [63:0] rex_expected [0:REX_STATE_WORDS-1];

    task check_rex_state;
        input [255:0] name;
        integer k;
        reg [63:0] got;
        integer mismatches;
        begin
            mismatches = 0;
            for (k = 0; k < 32; k = k + 1) begin
                got = u_cpu.R[k];
                if (got !== rex_expected[k]) begin
                    $display("FAIL %0s: R%0d=%h expected=%h",
                             name, k, got, rex_expected[k]);
                    mismatches = mismatches + 1;
                end
            end
            got = u_cpu.flags;
            if (got !== rex_expected[32]) begin
                $display("FAIL %0s: FLAGS=%h expected=%h",
                         name, got, rex_expected[32]);
                mismatches = mismatches + 1;
            end
            got = u_cpu.psel;
            if (got !== rex_expected[33]) begin
                $display("FAIL %0s: PSEL=%0d expected=%0d",
                         name, got, rex_expected[33]);
                mismatches = mismatches + 1;
            end
            got = u_cpu.xsel;
            if (got !== rex_expected[34]) begin
                $display("FAIL %0s: XSEL=%0d expected=%0d",
                         name, got, rex_expected[34]);
                mismatches = mismatches + 1;
            end
            got = u_cpu.spsel;
            if (got !== rex_expected[35]) begin
                $display("FAIL %0s: SPSEL=%0d expected=%0d",
                         name, got, rex_expected[35]);
                mismatches = mismatches + 1;
            end
            got = u_cpu.fpcsr;
            if (got !== rex_expected[36]) begin
                $display("FAIL %0s: FPCSR=%h expected=%h",
                         name, got, rex_expected[36]);
                mismatches = mismatches + 1;
            end
            for (k = 0; k < 512; k = k + 1) begin
                got = {mem[8*k+7], mem[8*k+6], mem[8*k+5], mem[8*k+4],
                       mem[8*k+3], mem[8*k+2], mem[8*k+1], mem[8*k]};
                if (got !== rex_expected[37 + k]) begin
                    if (mismatches < 40)
                        $display("FAIL %0s: mem[%h]=%h expected=%h",
                                 name, 8*k, got, rex_expected[37 + k]);
                    mismatches = mismatches + 1;
                end
            end
            // Every address the program uses lies below 4 KiB.
            for (k = 4096; k < 8192; k = k + 1) begin
                if (mem[k] !== 8'h00) begin
                    if (mismatches < 40)
                        $display("FAIL %0s: stray write at %h", name, k);
                    mismatches = mismatches + 1;
                end
            end
            if (mismatches == 0)
                pass = pass + 1;
            else
                fail = fail + 1;
        end
    endtask

    // ========================================================================
    // Tests
    // ========================================================================
    initial begin
        $dumpfile("tb_cpu_micro.vcd");
        $dumpvars(0, tb_cpu_micro);
        pass = 0;
        fail = 0;
        rst_n = 0;
        mex_done = 1'b0;
        mex_busy = 1'b0;
        mex_fault = MEX_FAULT_NONE;
        mex_fault_addr = 64'd0;
        mex_stall_cycle = 1'b0;
        next_mex_fault = MEX_FAULT_NONE;
        next_mex_fault_addr = 64'd0;
        mex_ack_enable = 1'b1;
        mex_zero_valid_r = 1'b0;
        mex_zero_r = 1'b0;
        next_mex_zero_valid = 1'b0;
        next_mex_zero = 1'b0;
        tacc_status = {43'd0, TACC_OWNER_NONE, 16'd0};
        tacc_ctl_done = 1'b0;
        tacc_ctl_fault = MEX_FAULT_NONE;
        next_tacc_ctl_fault = MEX_FAULT_NONE;
        tacc_ctl_ack_enable = 1'b1;
        tile_csr_done = 1'b0;
        tile_csr_ack_enable = 1'b1;
        tile_csr_delay_cycles = 0;
        tile_csr_countdown = 0;
        tile_csr_seen = 1'b0;
        tile_csr_seen_wen = 1'b0;
        tile_csr_seen_addr = 8'd0;
        tile_csr_seen_wdata = 64'd0;
        tile_acc[0] = 64'd0;
        tile_acc[1] = 64'd0;
        tile_acc[2] = 64'd0;
        tile_acc[3] = 64'd0;
        cl_priv_level = 1'b0;
        mex_dispatch_count = 0;
        tacc_ctl_dispatch_count = 0;
        tacc_priv_fault_count = 0;
        tile_csr_dispatch_count = 0;
        tile_csr_write_count = 0;
        tile_csr_read_count = 0;
        tile_csr_hold_cycles = 0;
        tile_csr_hold_errors = 0;
        bus_error = 1'b0;
        bus_fault_enable = 1'b0;
        bus_fault_addr = 64'd0;
        bus_fault_wen = 1'b0;
        bus_fault_once = 1'b0;
        irq_ipi = 1'b0;

        // ============================================================
        // TEST 1: NOP + HALT
        // ============================================================
        $display("Test 1: NOP + HALT");
        clear_mem;
        // Program at 0x0000 (R3 = PC, starts at 0):
        //   NOP   = 0x01
        //   NOP   = 0x01
        //   HALT  = 0x02
        mem[0] = 8'h01;
        mem[1] = 8'h01;
        mem[2] = 8'h02;
        reset_cpu;
        wait_halt(200);
        // PC (R3) should be at 0x03 (past the HALT)
        check_reg(3, 64'h03, "T1 PC after NOP+HALT");

        // ============================================================
        // TEST 2: LDI + INC + DEC + HALT
        // ============================================================
        $display("Test 2: LDI + INC + DEC + HALT");
        clear_mem;
        // LDI R5, 42  → 0x60 0x50 0x2A  (FAM_IMM=6, sub=0, dst=R5[7:4])
        // INC R5      → 0x15            (FAM_INC=1, nib=5)
        // DEC R5      → 0x25            (FAM_DEC=2, nib=5)
        // HALT        → 0x02
        mem[0] = 8'h60; mem[1] = 8'h50; mem[2] = 8'h2A;
        mem[3] = 8'h15;
        mem[4] = 8'h25;
        mem[5] = 8'h02;
        reset_cpu;
        wait_halt(300);
        check_reg(5, 64'd42, "T2 R5=42 (LDI+INC+DEC)");

        // ============================================================
        // TEST 3: ALU ADD register-register
        // ============================================================
        $display("Test 3: ALU ADD");
        clear_mem;
        // LDI R4, 8   → 0x60 0x40 0x08
        // LDI R5, 42  → 0x60 0x50 0x2A
        // ADD R4, R5  → 0x70 0x45  (FAM_ALU=7, sub=0=ADD, byte1={R4,R5})
        // HALT        → 0x02
        mem[0] = 8'h60; mem[1] = 8'h40; mem[2] = 8'h08;
        mem[3] = 8'h60; mem[4] = 8'h50; mem[5] = 8'h2A;
        mem[6] = 8'h70; mem[7] = 8'h45;
        mem[8] = 8'h02;
        reset_cpu;
        wait_halt(400);
        check_reg(4, 64'd50, "T3 R4=50 (8+42)");
        check_reg(5, 64'd42, "T3 R5=42 unchanged");

        // ============================================================
        // TEST 4: CMP + flags
        // ============================================================
        $display("Test 4: CMP + flags");
        clear_mem;
        // LDI R4, 10  → 0x60 0x40 0x0A
        // LDI R5, 10  → 0x60 0x50 0x0A
        // CMP R4, R5  → 0x77 0x45 (FAM_ALU=7, sub=7=CMP)
        // HALT        → 0x02
        mem[0] = 8'h60; mem[1] = 8'h40; mem[2] = 8'h0A;
        mem[3] = 8'h60; mem[4] = 8'h50; mem[5] = 8'h0A;
        mem[6] = 8'h77; mem[7] = 8'h45;
        mem[8] = 8'h02;
        reset_cpu;
        wait_halt(400);
        // CMP doesn't modify Rd
        check_reg(4, 64'd10, "T4 R4=10 unchanged after CMP");
        // Z should be set (equal)
        check_flag_bit(u_cpu.flags[0], 1'b1, "T4 Z=1 (equal)");

        // ============================================================
        // TEST 5: Memory store + load
        // ============================================================
        $display("Test 5: STR + LDN");
        clear_mem;
        // LDI R4, 99      → 0x60 0x40 0x63    ; R4 = 99
        // LDI R6, 0        → 0x60 0x60 0x00    ; R6 = 0 (will load into R6)
        // LDI R7, 0x80     → 0x60 0x70 0x80    ; R7 = 0x80 (address)
        // STR R7, R4       → 0x54 0x74         ; M(R7) = R4 = 99
        //   STR Rd,Rs: nib=4, byte1={Rd_addr, Rs}: Rd_addr=R7 → upper nibble
        //   Actually: STR encoding: nib=4, byte1[7:4]=address_reg, byte1[3:0]=data_reg
        //   STR R7, R4: byte1 = {R7=7, R4=4} = 0x74
        // LDN R6, R7       → 0x50 0x67         ; R6 = M(R7)
        //   LDN: nib=0, byte1[7:4]=dst, byte1[3:0]=src_addr
        //   LDN R6, R7: byte1 = {R6=6, R7=7} = 0x67
        // HALT             → 0x02
        mem[ 0] = 8'h60; mem[ 1] = 8'h40; mem[ 2] = 8'h63;   // LDI R4, 99
        mem[ 3] = 8'h60; mem[ 4] = 8'h60; mem[ 5] = 8'h00;   // LDI R6, 0
        mem[ 6] = 8'h60; mem[ 7] = 8'h70; mem[ 8] = 8'h80;   // LDI R7, 0x80
        mem[ 9] = 8'h54; mem[10] = 8'h74;                     // STR R7, R4
        mem[11] = 8'h50; mem[12] = 8'h67;                     // LDN R6, R7
        mem[13] = 8'h02;                                        // HALT
        reset_cpu;
        wait_halt(600);
        check_reg(6, 64'd99, "T5 R6=99 (STR+LDN round-trip)");

        // ============================================================
        // TEST 6: Short branch (BR NE to loop, counts R5 from 0→5)
        // ============================================================
        $display("Test 6: Branch loop");
        clear_mem;
        // LDI R5, 0    → 0x60 0x50 0x00     addr 0x00
        // LDI R6, 5    → 0x60 0x60 0x05     addr 0x03
        // INC R5       → 0x15               addr 0x06
        // CMP R5, R6   → 0x77 0x56          addr 0x07
        // BR NE, -5    → 0x32 0xFB          addr 0x09
        //   BR NE: nib=2 (NE), target=0x06
        //   offset = target - addr + ibuf_len = 0x06 - 0x09 + 2 = -1
        //   Wait: target = addr + offset - ibuf_len
        //   0x06 = 0x09 + offset - 2  → offset = -1
        //   -1 as signed byte = 0xFF
        //   Actually let me recompute: PC at BR is 0x09. ibuf_len=2.
        //   New PC = old_PC + offset - ibuf_len = 0x09 + offset - 2
        //   We want new PC = 0x06
        //   0x06 = 0x09 + offset - 2  → offset = -1 (0xFF)
        // HALT         → 0x02               addr 0x0B
        mem[16'h00] = 8'h60; mem[16'h01] = 8'h50; mem[16'h02] = 8'h00;  // LDI R5, 0
        mem[16'h03] = 8'h60; mem[16'h04] = 8'h60; mem[16'h05] = 8'h05;  // LDI R6, 5
        mem[16'h06] = 8'h15;                                              // INC R5
        mem[16'h07] = 8'h77; mem[16'h08] = 8'h56;                        // CMP R5, R6
        mem[16'h09] = 8'h32; mem[16'h0A] = 8'hFB;                        // BR NE, -5
        mem[16'h0B] = 8'h02;                                              // HALT
        reset_cpu;
        wait_halt(2000);
        if (!timeout)
            check_reg(5, 64'd5, "T6 R5=5 (counted via branch loop)");
        else begin
            $display("FAIL T6: timed out during branch loop");
            fail = fail + 1;
        end

        // ============================================================
        // TEST 7: a stripped MEMALU opcode raises ILLEGAL_OP.
        // cl_ivt_base is wired to 0x100; IVEC 2 points to 0x110.
        // ============================================================
        $display("Test 7: stripped MEMALU trap");
        clear_mem;
        mem[16'h00] = 8'h60; mem[16'h01] = 8'hF0; mem[16'h02] = 8'h00;
        mem[16'h03] = 8'h62; mem[16'h04] = 8'hF0; mem[16'h05] = 8'h7F;
        mem[16'h06] = 8'h62; mem[16'h07] = 8'hF0; mem[16'h08] = 8'h7F;
        mem[16'h09] = 8'h80;  // MEMALU is stripped on micro-cores
        mem[16'h0A] = 8'h02;  // must not execute
        mem[16'h80] = 8'h02;  // trap handler: HALT
        mem[16'h110] = 8'h80; // IVT[ILLEGAL_OP] = 0x80 (little-endian)

        reset_cpu;
        wait_halt(2000);
        if (!timeout) begin
            if (u_cpu.R[3] == 64'h0B) begin
                $display("FAIL T7: stripped MEMALU did not trap");
                fail = fail + 1;
            end else begin
                // Should be at 0x81 (handler HALT at 0x80, advanced by 1)
                check_reg(3, 64'h81, "T7 PC=0x81 (trapped to handler)");
                if (u_cpu.ivec_id !== IRQX_ILLEGAL_OP) begin
                    $display("FAIL T7: IVEC=%0d expected ILLEGAL_OP=%0d",
                             u_cpu.ivec_id, IRQX_ILLEGAL_OP);
                    fail = fail + 1;
                end else begin
                    pass = pass + 1;
                end
            end
        end else begin
            $display("FAIL T7: timed out");
            fail = fail + 1;
        end

        // ============================================================
        // TEST 8: CSR read CPUID (micro-core identifier)
        // ============================================================
        $display("Test 8: CSR CPUID");
        clear_mem;
        // CSRR R0, CPUID → 0xD0 0x31  (CSRR: nib[3]=0, nib[2:0]=R0=0; CSR=0x31)
        // HALT            → 0x02
        mem[0] = 8'hD0; mem[1] = 8'h31;
        mem[2] = 8'h02;
        reset_cpu;
        wait_halt(200);
        check_reg(0, 64'h4D50_3634_0001_4D43, "T8 CPUID=MP64 v1 MC");

        // ============================================================
        // TEST 9: SEP / SEX
        // ============================================================
        $display("Test 9: SEP + SEX");
        clear_mem;
        // R3 = PC initially. Put a program at 0x00 that switches PC to R4.
        // LDI R4, 0x20    → 0x60 0x40 0x20   ; R4 = 0x20
        // SEP R4          → 0xA4             ; psel = 4, R4 becomes PC
        // (next instruction fetched from 0x20)
        // At 0x20: HALT   → 0x02
        mem[0] = 8'h60; mem[1] = 8'h40; mem[2] = 8'h20;  // LDI R4, 0x20
        mem[3] = 8'hA4;                                     // SEP R4
        mem[16'h20] = 8'h02;                                // HALT
        reset_cpu;
        wait_halt(300);
        // After SEP R4, psel=4 and R4=0x20 was used as PC. After HALT, PC=0x21.
        check_reg(4, 64'h21, "T9 R4=0x21 (SEP to R4, halted at 0x20+1)");

        // ============================================================
        // TEST 10: CRC.INIT is a bare two-byte instruction.
        // The following INC must remain a distinct opcode.
        // ============================================================
        $display("Test 10: bare CRC.INIT length");
        clear_mem;
        mem[0] = 8'hFB; mem[1] = 8'h00;  // CRC.INIT
        mem[2] = 8'h15;                   // INC R5
        mem[3] = 8'h02;                   // HALT
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd1, "T10 bare CRC.INIT preserves next opcode");

        // ============================================================
        // TEST 11: CRC.FINRAW is a three-byte register operation.
        // ============================================================
        $display("Test 11: CRC.FINRAW register form");
        clear_mem;
        mem[0] = 8'hFB; mem[1] = 8'h06; mem[2] = 8'h50;
        mem[3] = 8'h16;                   // INC R6
        mem[4] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'h0123_4567_89AB_CDEF,
                  "T11 CRC.FINRAW writes destination");
        check_reg(6, 64'd1, "T11 CRC.FINRAW preserves next opcode");

        if (crc_op !== ISA_CRC_FINRAW || crc_imm8 !== 8'h50) begin
            $display("FAIL T11: CRC request op=%0d operand=%02h",
                     crc_op, crc_imm8);
            fail = fail + 1;
        end else begin
            pass = pass + 1;
        end

        // Reserved CRC operations now begin at 7 and remain bare traps.
        // Inspect the pushed return PC after vectoring: the live program
        // counter is independently advanced during decode and cannot prove
        // that the trap frame captured the same post-instruction address.
        $display("Test 11b: reserved CRC sub-op trap return PC");
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'hFB; mem[4] = 8'h07;
        mem[5] = 8'h15;
        install_vector(IRQX_ILLEGAL_OP, 8'h40);
        mem[8'h40] = 8'h02;
        reset_cpu;
        wait_halt(2000);
        check64_value(u_cpu.ivec_id, IRQX_ILLEGAL_OP,
                      "T11b reserved CRC vector");
        check_mem_qword_le(13'h070, 64'd5,
                           "T11b reserved CRC saved end PC");
        check_reg(5, 64'd0, "T11b next opcode not executed");

        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'hF2;
        mem[4] = 8'hFB; mem[5] = 8'h07;
        mem[6] = 8'h15;
        install_vector(IRQX_ILLEGAL_OP, 8'h40);
        mem[8'h40] = 8'h02;
        reset_cpu;
        wait_halt(2000);
        check64_value(u_cpu.ivec_id, IRQX_ILLEGAL_OP,
                      "T11b REX+reserved CRC vector");
        check_mem_qword_le(13'h070, 64'd6,
                           "T11b REX+reserved CRC saved end PC");
        check_reg(5, 64'd0, "T11b REX next opcode not executed");

        // ============================================================
        // TEST 11c: SKIP resolves normal EXT.CRYPTO body lengths from the
        // sub-op rather than always consuming the three-byte maximum.
        // ============================================================
        $display("Test 11c: SKIP normal CRC forms");
        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30; // SKIP.AL
        mem[2] = 8'hFB; mem[3] = 8'h00; // bare CRC.INIT
        mem[4] = 8'h15;
        mem[5] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd1, "T11c SKIP bare CRC reaches next opcode");
        check_reg(3, 64'd6, "T11c SKIP bare CRC exact length");

        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30;
        mem[2] = 8'hFB; mem[3] = 8'h07; // bare reserved CRC op
        mem[4] = 8'h15;
        mem[5] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd1, "T11c SKIP reserved CRC reaches next opcode");
        check_reg(3, 64'd6, "T11c SKIP reserved CRC exact length");
        if (u_cpu.ivec_id !== 8'd0) begin
            $display("FAIL T11c: skipped reserved CRC trapped, ivec=%02h",
                     u_cpu.ivec_id);
            fail = fail + 1;
        end else begin
            pass = pass + 1;
        end

        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30;
        mem[2] = 8'hFB; mem[3] = 8'h06; mem[4] = 8'h50;
        mem[5] = 8'h16;
        mem[6] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd0, "T11c SKIP FINRAW does not execute");
        check_reg(6, 64'd1, "T11c SKIP FINRAW reaches next opcode");
        check_reg(3, 64'd7, "T11c SKIP FINRAW exact length");

        // ============================================================
        // TEST 11d: a redundant REX prefix contributes one byte while the
        // following CRC sub-op still selects its two- or three-byte body.
        // ============================================================
        $display("Test 11d: SKIP redundant REX + CRC forms");
        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30;
        mem[2] = 8'hF2;                  // redundant REX.D
        mem[3] = 8'hFB; mem[4] = 8'h07; // bare reserved CRC op
        mem[5] = 8'h15;
        mem[6] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd1, "T11d SKIP REX+reserved reaches next opcode");
        check_reg(3, 64'd7, "T11d SKIP REX+reserved exact length");
        if (u_cpu.ivec_id !== 8'd0) begin
            $display("FAIL T11d: skipped REX+reserved CRC trapped");
            fail = fail + 1;
        end else begin
            pass = pass + 1;
        end

        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30;
        mem[2] = 8'hF2;
        mem[3] = 8'hFB; mem[4] = 8'h06; mem[5] = 8'h50;
        mem[6] = 8'h16;
        mem[7] = 8'h02;
        reset_cpu;
        wait_halt(500);
        check_reg(5, 64'd0, "T11d SKIP REX+FINRAW does not execute");
        check_reg(6, 64'd1, "T11d SKIP REX+FINRAW reaches next opcode");
        check_reg(3, 64'd8, "T11d SKIP REX+FINRAW exact length");

        // ============================================================
        // TEST 12: TRAP + RTI preserves the documented stack frame.
        // Trap entry pushes FLAGS first and the return PC second, so
        // RTI pops PC first and then restores FLAGS (including IE).
        // ============================================================
        $display("Test 12: TRAP + RTI stack-frame round trip");
        clear_mem;
        mem[16'h00] = 8'h60; mem[16'h01] = 8'hF0; mem[16'h02] = 8'h80;
        mem[16'h03] = 8'h0F;  // TRAP; return PC is 0x04
        mem[16'h04] = 8'h02;  // HALT after RTI
        mem[16'h40] = 8'h04;  // RTI handler
        mem[16'h130] = 8'h40; // IVT[SW_TRAP] = 0x40 (little-endian)

        reset_cpu;
        wait_halt(2000);
        if (!timeout) begin
            check_reg(3, 64'h05, "T12 PC resumes after TRAP");
            check_reg(15, 64'h80, "T12 SP restored after RTI");
            if (u_cpu.flags !== 8'h40) begin
                $display("FAIL T12 FLAGS=%h expected=40", u_cpu.flags);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
            check_mem_qword_le(13'h070, 64'h04,
                               "T12 stack top stores return PC");
            check_mem_qword_le(13'h078, 64'h40,
                               "T12 lower frame stores saved FLAGS");
        end else begin
            $display("FAIL T12: timed out");
            fail = fail + 1;
        end

        // ============================================================
        // TEST 13: division by zero remains distinct from ILLEGAL_OP.
        // ============================================================
        $display("Test 13: DIV_ZERO vector");
        clear_mem;
        mem[16'h00] = 8'h60; mem[16'h01] = 8'hF0; mem[16'h02] = 8'h80;
        mem[16'h03] = 8'h60; mem[16'h04] = 8'h40; mem[16'h05] = 8'h0A;
        mem[16'h06] = 8'hC5; mem[16'h07] = 8'h45; // UDIV R4,R5; R5=0
        mem[16'h08] = 8'h02;                       // must not execute
        mem[16'h40] = 8'h02;                       // DIV_ZERO handler: HALT
        mem[16'h120] = 8'h40;                      // IVT[DIV_ZERO] = 0x40

        reset_cpu;
        wait_halt(2000);
        if (!timeout) begin
            check_reg(3, 64'h41, "T13 PC=0x41 (DIV_ZERO handler)");
            if (u_cpu.ivec_id !== IRQX_DIV_ZERO) begin
                $display("FAIL T13: IVEC=%0d expected DIV_ZERO=%0d",
                         u_cpu.ivec_id, IRQX_DIV_ZERO);
                fail = fail + 1;
            end else begin
                pass = pass + 1;
            end
        end else begin
            $display("FAIL T13: timed out");
            fail = fail + 1;
        end

        // ============================================================
        // Counter closure: one normally retired MEX and three explicit
        // transfer/target wait cycles remain caller-private.
        // ============================================================
        $display("Counter closure: MEX retirement and stalls");
        clear_mem;
        mem[0] = 8'hE0; mem[1] = 8'h00;  // legal T.ADD
        mem[2] = 8'h02;                   // HALT
        mex_ack_enable = 1'b0;
        mex_dispatch_count = 0;
        reset_cpu;
        timeout = 1;
        for (i = 0; i < 200; i = i + 1) begin
            @(negedge clk);
            if (u_cpu.cpu_state == CPU_MEX_WAIT) begin
                timeout = 0;
                i = 200;
            end
        end
        if (timeout)
            $fatal(1, "microcore did not enter MEX wait for counter test");
        mex_stall_cycle = 1'b1;
        repeat (3) @(posedge clk);
        @(negedge clk);
        mex_stall_cycle = 1'b0;
        force mex_done = 1'b1;
        @(posedge clk);
        #1;
        release mex_done;
        mex_ack_enable = 1'b1;
        wait_halt(200);
        check64_value(u_cpu.perf_tileops, 64'd1,
                      "successful microcore MEX increments PERF_TILEOPS");
        check64_value(u_cpu.perf_stalls, 64'd3,
                      "microcore records exact explicit MEX stalls");

        // ============================================================
        // TEST 14: malformed TACC encodings pretrap without MEX.
        // ============================================================
        $display("Test 14: TACC encoding pretraps");
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'hE1; mem[4] = 8'h26;
        mem[5] = 8'h02;
        install_vector(IRQX_ILLEGAL_OP, 8'h40);
        mem[8'h40] = 8'h02;
        mex_dispatch_count = 0;
        cl_priv_level = 1'b0;
        reset_cpu;
        @(negedge clk);
        u_cpu.trap_addr = 64'h0123_4567_89AB_CDEF;
        wait_halt(2000);
        check64_value(mex_dispatch_count, 64'd0,
                      "noncanonical TAMAC emits no MEX");
        check64_value(u_cpu.ivec_id, IRQX_ILLEGAL_OP,
                      "noncanonical TAMAC vector");
        check_mem_qword_le(13'h070, 64'd5,
                           "noncanonical TAMAC saved end PC");
        check64_value(u_cpu.trap_addr, 64'h0123_4567_89AB_CDEF,
                      "noncanonical TAMAC preserves TRAP_ADDR");

        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'hF8; mem[4] = 8'hE3; mem[5] = 8'h22;
        mem[6] = 8'h02;
        install_vector(IRQX_ILLEGAL_OP, 8'h40);
        mem[8'h40] = 8'h02;
        mex_dispatch_count = 0;
        reset_cpu;
        wait_halt(2000);
        check64_value(mex_dispatch_count, 64'd0,
                      "noncanonical lifecycle emits no MEX");
        check_mem_qword_le(13'h070, 64'd6,
                           "noncanonical lifecycle saved end PC");

        // ============================================================
        // TEST 14b: immediate operands, RROT control bytes, SKIP over MEX,
        // and completion Z updates.  Each control byte is 0x02, which would
        // be HALT if a short length executed it.
        // ============================================================
        $display("Test 14b: MEX operand bytes, lengths, and Z");
        clear_mem;
        mem[0] = 8'hE9; mem[1] = 8'h07; mem[2] = 8'h02;
        run_mex_program(2000);
        check64_value(mex_dispatch_count, 64'd1, "immediate TMUL dispatches");
        check64_value({61'd0, captured_mex_funct}, 64'd0,
                      "immediate TMUL forces function zero");
        check64_value({56'd0, captured_mex_imm8}, 64'h07,
                      "immediate TMUL carries the function byte");
        check64_value(u_cpu.R[u_cpu.psel], 64'd3, "immediate TMUL length");

        clear_mem;
        mem[0] = 8'hE3; mem[1] = 8'h07; mem[2] = 8'h02; mem[3] = 8'h02;
        run_mex_program(2000);
        check64_value({56'd0, captured_mex_imm8}, 64'h02, "RROT control byte");
        check64_value(u_cpu.R[u_cpu.psel], 64'd4, "RROT length");

        clear_mem;
        mem[0] = 8'hE7; mem[1] = 8'h07; mem[2] = 8'h03; mem[3] = 8'h02;
        mem[4] = 8'h02;
        run_mex_program(2000);
        check64_value({56'd0, captured_mex_imm8}, 64'h02,
                      "broadcast RROT control byte");
        check64_value(u_cpu.R[u_cpu.psel], 64'd5, "broadcast RROT length");

        clear_mem;
        mem[0] = 8'hF6; mem[1] = 8'h30;
        mem[2] = 8'hE7; mem[3] = 8'h07; mem[4] = 8'h03; mem[5] = 8'h02;
        mem[6] = 8'h02;
        run_mex_program(2000);
        check64_value(mex_dispatch_count, 64'd0, "SKIP over RROT dispatches nothing");
        check64_value(u_cpu.R[u_cpu.psel], 64'd7, "SKIP over broadcast RROT");

        clear_mem;
        mem[0] = 8'hE2; mem[1] = 8'h00; mem[2] = 8'h02;
        next_mex_zero_valid = 1'b1;
        next_mex_zero = 1'b1;
        run_mex_program(2000);
        check64_value({63'd0, u_cpu.flags[0]}, 64'd1, "completion sets Z");
        next_mex_zero = 1'b0;
        run_mex_program(2000);
        check64_value({63'd0, u_cpu.flags[0]}, 64'd0, "completion clears Z");
        next_mex_zero_valid = 1'b0;

        // ============================================================
        // TEST 15: all precise MEX completion faults.
        // ============================================================
        $display("Test 15: precise MEX completion faults");
        run_mex_fault_case(MEX_FAULT_ILLEGAL, IRQX_ILLEGAL_OP,
                           64'h1111, 64'hCAFE_BABE_DEAD_BEEF);
        run_mex_fault_case(MEX_FAULT_ALIGN, IRQX_ALIGN,
                           64'h2222, 64'h2222);
        run_mex_fault_case(MEX_FAULT_BUS, IRQX_BUS,
                           64'h3333, 64'h3333);
        run_mex_fault_case(MEX_FAULT_PRIV, IRQX_PRIV,
                           64'h4444, 64'h4444);

        // ============================================================
        // TEST 16: dedicated TACC status/control paths.
        // ============================================================
        $display("Test 16: TACC status/control");
        clear_mem;
        tacc_status = 64'h0123_4567_89AB_CDEF;
        mem[0] = 8'hD1; mem[1] = CSR_TACC_STATUS;
        mem[2] = 8'hD2; mem[3] = CSR_TACC_CTL;
        mem[4] = 8'h02;
        cl_priv_level = 1'b0;
        reset_cpu;
        wait_halt(2000);
        check_reg(1, 64'h0123_4567_89AB_CDEF,
                  "TACC_STATUS dedicated read");
        check_reg(2, 64'd0, "TACC_CTL reads zero");
        check64_value(u_cpu.perf_tileops, 64'd0,
                      "TACC status/control reads are not tile operations");

        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'h10; mem[2] = 8'h01;
        mem[3] = 8'hD9; mem[4] = CSR_TACC_CTL;
        mem[5] = 8'h02;
        tacc_ctl_ack_enable = 1'b0;
        next_tacc_ctl_fault = MEX_FAULT_NONE;
        tacc_ctl_dispatch_count = 0;
        reset_cpu;
        timeout = 1;
        for (i = 0; i < 200; i = i + 1) begin
            @(posedge clk);
            if (u_cpu.cpu_state == CPU_CSR_WAIT) begin
                timeout = 0;
                i = 200;
            end
        end
        if (timeout) begin
            $display("FAIL T16: control write did not enter CSR_WAIT");
            fail = fail + 1;
        end else begin
            repeat (3) begin
                @(negedge clk);
                check64_value(tacc_ctl_valid, 64'd1,
                              "TACC_CTL valid remains held");
                check64_value(tacc_ctl_wdata, 64'd1,
                              "TACC_CTL data remains held");
            end
        end
        tacc_ctl_ack_enable = 1'b1;
        wait_halt(2000);
        check64_value(tacc_ctl_dispatch_count, 64'd1,
                      "TACC_CTL publishes one transaction");
        check64_value(u_cpu.perf_tileops, 64'd0,
                      "TACC_CTL write is not a tile operation");

        // User FORCE_RELEASE must pretrap, notify the cluster, and never
        // reach the control sideband.
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'h60; mem[4] = 8'h10; mem[5] = 8'h01;
        mem[6] = 8'hD9; mem[7] = CSR_TACC_CTL;
        mem[8] = 8'h02;
        install_vector(IRQX_PRIV, 8'h40);
        mem[8'h40] = 8'h02;
        cl_priv_level = 1'b1;
        tacc_ctl_dispatch_count = 0;
        tacc_priv_fault_count = 0;
        reset_cpu;
        wait_halt(2000);
        check64_value(tacc_ctl_dispatch_count, 64'd0,
                      "user FORCE_RELEASE emits no control request");
        check64_value(tacc_priv_fault_count, 64'd1,
                      "user FORCE_RELEASE notifies cluster privilege");
        check64_value(u_cpu.ivec_id, IRQX_PRIV,
                      "user FORCE_RELEASE vector");
        check_mem_qword_le(13'h070, 64'd8,
                           "user FORCE_RELEASE saved end PC");

        // Reserved-only writes remain legal in user mode.
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'h10; mem[2] = 8'h02;
        mem[3] = 8'hD9; mem[4] = CSR_TACC_CTL;
        mem[5] = 8'h02;
        tacc_ctl_dispatch_count = 0;
        tacc_priv_fault_count = 0;
        reset_cpu;
        wait_halt(2000);
        check64_value(tacc_ctl_dispatch_count, 64'd1,
                      "user reserved-only control is acknowledged");
        check64_value(tacc_priv_fault_count, 64'd0,
                      "reserved-only control does not fault privilege");

        // ============================================================
        // TEST 17: shared engine CSR requests are acknowledged and held.
        // ============================================================
        $display("Test 17: acknowledged shared engine CSRs");
        clear_mem;
        // Exercise both the authoritative ACC and SHA metadata paths.
        mem[0] = 8'h60; mem[1] = 8'h40; mem[2] = 8'h5A;
        mem[3] = 8'hDC; mem[4] = CSR_ACC2;
        mem[5] = 8'hD5; mem[6] = CSR_ACC2;
        mem[7] = 8'h60; mem[8] = 8'h60; mem[9] = 8'h02;
        mem[10] = 8'hDE; mem[11] = CSR_SHA_MODE;
        mem[12] = 8'hD7; mem[13] = CSR_SHA_MODE;
        mem[14] = 8'h02;
        tile_acc[2] = 64'hDEAD_BEEF_CAFE_BABE;
        tile_sha_mode = 2'd0;
        tile_csr_delay_cycles = 6;
        tile_csr_ack_enable = 1'b1;
        tile_csr_dispatch_count = 0;
        tile_csr_write_count = 0;
        tile_csr_read_count = 0;
        tile_csr_hold_cycles = 0;
        tile_csr_hold_errors = 0;
        reset_cpu;

        timeout = 1;
        for (i = 0; i < 400; i = i + 1) begin
            @(posedge clk);
            if (u_cpu.cpu_state == CPU_TILE_CSR_WAIT && tile_csr_req) begin
                timeout = 0;
                i = 400;
            end
        end
        if (timeout)
            $fatal(1, "shared ACC write did not enter TILE_CSR_WAIT");

        repeat (3) begin
            @(negedge clk);
            check64_value(tile_csr_req, 64'd1,
                          "ACC write request remains held");
            check64_value(tile_csr_wen, 64'd1,
                          "ACC write direction remains held");
            check64_value(tile_csr_addr, CSR_ACC2,
                          "ACC write address remains held");
            check64_value(tile_csr_wdata, 64'h5A,
                          "ACC write data remains held");
        end

        wait_halt(2000);
        check64_value(tile_csr_dispatch_count, 64'd4,
                      "ACC/SHA writes and reads each dispatch once");
        check64_value(tile_csr_write_count, 64'd2,
                      "ACC/SHA writes complete once");
        check64_value(tile_csr_read_count, 64'd2,
                      "ACC/SHA reads complete once");
        check64_value(tile_csr_hold_errors, 64'd0,
                      "ACC request fields stay stable until done");
        check64_value(tile_acc[2], 64'h5A,
                      "ACC write updates shared accumulator");
        check_reg(5, 64'h5A,
                  "ACC read writes captured destination GPR");
        check64_value(tile_sha_mode, 64'd2,
                      "SHA metadata write updates shared state");
        check_reg(7, 64'd2,
                  "SHA metadata read writes captured destination GPR");
        if (tile_csr_hold_cycles < 24)
            $fatal(1, "delayed CSR responder observed only %0d held cycles",
                   tile_csr_hold_cycles);
        tile_csr_delay_cycles = 0;

        // ============================================================
        // TEST 18: the cluster response-error sideband creates a precise,
        // unmaskable data fault.  Keep IE clear and IPI high so BUS must be
        // selected synchronously, and ensure sentinel data is never written.
        // ============================================================
        $display("Test 18: precise main-bus response errors");
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'h60; mem[4] = 8'h40; mem[5] = 8'h90;
        mem[6] = 8'h60; mem[7] = 8'h60; mem[8] = 8'h5A;
        mem[9] = 8'h50; mem[10] = 8'h64; // LDR.64 R6,[R4]
        mem[11] = 8'h02;
        install_vector(IRQX_BUS, 8'h40);
        mem[8'h40] = 8'h02;
        cl_priv_level = 1'b0;
        bus_fault_enable = 1'b1;
        bus_fault_addr = 64'h90;
        bus_fault_wen = 1'b0;
        reset_cpu;
        @(negedge clk);
        u_cpu.flags = 8'h25;
        irq_ipi = 1'b1;
        wait_halt(2000);
        bus_fault_enable = 1'b0;
        irq_ipi = 1'b0;
        check64_value(u_cpu.ivec_id, IRQX_BUS,
                      "bus read error vector with IE clear");
        check64_value(u_cpu.trap_addr, 64'h90,
                      "bus read error faulting address");
        check_reg(6, 64'h5A,
                  "bus read error suppresses sentinel writeback");
        check_mem_qword_le(13'h070, 64'd11,
                           "bus read error saves current end PC");
        check_mem_qword_le(13'h078, 64'h25,
                           "bus read error saves flags with IE clear");

        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'hF0; mem[2] = 8'h80;
        mem[3] = 8'h60; mem[4] = 8'h40; mem[5] = 8'h98;
        mem[6] = 8'h60; mem[7] = 8'h50; mem[8] = 8'h66;
        mem[9] = 8'h54; mem[10] = 8'h45; // STR.64 [R4],R5
        mem[11] = 8'h02;
        mem[8'h98] = 8'hA5; mem[8'h99] = 8'hA5;
        mem[8'h9A] = 8'hA5; mem[8'h9B] = 8'hA5;
        mem[8'h9C] = 8'hA5; mem[8'h9D] = 8'hA5;
        mem[8'h9E] = 8'hA5; mem[8'h9F] = 8'hA5;
        install_vector(IRQX_BUS, 8'h40);
        mem[8'h40] = 8'h02;
        bus_fault_enable = 1'b1;
        bus_fault_addr = 64'h98;
        bus_fault_wen = 1'b1;
        reset_cpu;
        @(negedge clk);
        u_cpu.flags = 8'h21;
        irq_ipi = 1'b1;
        wait_halt(2000);
        bus_fault_enable = 1'b0;
        irq_ipi = 1'b0;
        check64_value(u_cpu.ivec_id, IRQX_BUS,
                      "bus write error vector with IE clear");
        check64_value(u_cpu.trap_addr, 64'h98,
                      "bus write error faulting address");
        check_mem_qword_le(13'h098, 64'hA5A5_A5A5_A5A5_A5A5,
                           "bus write error does not retire store");
        check_mem_qword_le(13'h070, 64'd11,
                           "bus write error saves current end PC");
        check_mem_qword_le(13'h078, 64'h21,
                           "bus write error saves flags with IE clear");

        // Microcores fetch through the same cluster port.  A fetch response
        // error must trap before the sentinel byte enters the partial ibuf.
        clear_mem;
        install_vector(IRQX_BUS, 8'h40);
        mem[8'h40] = 8'h02;
        bus_fault_enable = 1'b1;
        bus_fault_addr = 64'd0;
        bus_fault_wen = 1'b0;
        reset_cpu;
        @(negedge clk);
        u_cpu.R[15] = 64'h80;
        u_cpu.flags = 8'h25;
        irq_ipi = 1'b1;
        wait_halt(2000);
        bus_fault_enable = 1'b0;
        irq_ipi = 1'b0;
        check64_value(u_cpu.ivec_id, IRQX_BUS,
                      "instruction response error vector");
        check64_value(u_cpu.trap_addr, 64'd0,
                      "instruction response error address");
        check64_value(u_cpu.ibuf_len, 64'd0,
                      "instruction response error discards partial ibuf");
        check_mem_qword_le(13'h070, 64'd0,
                           "instruction response error saves retry PC");
        check_mem_qword_le(13'h078, 64'h25,
                           "instruction response error saves flags");

        // ============================================================
        // IDL ends on a request whatever I is; with I clear it continues
        // at the next instruction without vectoring.
        // Program: IDL; INC R0; HALT
        // ============================================================
        clear_mem;
        mem[0] = 8'h00; mem[1] = 8'h10; mem[2] = 8'h02;
        reset_cpu;
        @(negedge clk);
        u_cpu.flags = 8'h00;
        wait_halt(2000);
        repeat (20) @(posedge clk);
        check64_value({63'd0, u_cpu.idle_wait}, 64'd1,
                      "IDL waits with no request");
        irq_ipi = 1'b1;
        repeat (40) @(posedge clk);
        irq_ipi = 1'b0;
        check_reg(0, 64'd1, "masked IPI resumes IDL");
        check64_value({56'd0, u_cpu.ivec_id}, 64'd0,
                      "masked IPI does not vector");

        // ============================================================
        // RTI and RET.L pop whole return addresses, whatever access the
        // last load made.  RET.L follows an LDA, whose advance must apply
        // once; RTI follows a byte store and a sign-extending byte load,
        // and returns to 0x380, whose low byte has its top bit set.
        // ============================================================
        $display("Test RTI/RET.L: return addresses after other loads");
        clear_mem;
        mem[16'h000] = 8'h60; mem[16'h001] = 8'hF0; mem[16'h002] = 8'h10; // LDI R15,0x10
        mem[16'h003] = 8'h68; mem[16'h004] = 8'hF8;                       // LSLI R15,8
        mem[16'h005] = 8'h60; mem[16'h006] = 8'h40; mem[16'h007] = 8'h60; // LDI R4,0x60
        mem[16'h008] = 8'h68; mem[16'h009] = 8'h44;                       // LSLI R4,4
        mem[16'h00A] = 8'h60; mem[16'h00B] = 8'h90; mem[16'h00C] = 8'h50; // LDI R9,0x50
        mem[16'h00D] = 8'h68; mem[16'h00E] = 8'h94;                       // LSLI R9,4
        mem[16'h00F] = 8'h40; mem[16'h010] = 8'h03; mem[16'h011] = 8'h6B; // LBR 0x37D
        mem[16'h37D] = 8'h0D; mem[16'h37E] = 8'h09;                       // CALL.L R9
        mem[16'h37F] = 8'h0F;                                              // TRAP
        mem[16'h380] = 8'h17;                                              // INC R7
        mem[16'h381] = 8'h02;                                              // HALT
        mem[16'h500] = 8'h51; mem[16'h501] = 8'h54;                       // LDA R5,R4
        mem[16'h502] = 8'h0E;                                              // RET.L
        install_vector(IRQX_SW_TRAP, 8'h80);
        mem[16'h080] = 8'h57; mem[16'h081] = 8'h45;                       // ST.B R4,R5
        mem[16'h082] = 8'h5C; mem[16'h083] = 8'h64;                       // LD.SB R6,R4
        mem[16'h084] = 8'h04;                                              // RTI
        reset_cpu;
        wait_halt(5000);
        check_reg(4, 64'h608, "RET.L after LDA: one advance");
        check_reg(7, 64'd1, "RTI returns after the TRAP");
        check_reg(3, 64'h382, "RTI returns to 0x380");
        check_reg(15, 64'h1000, "RTI restores the stack pointer");

        // ============================================================
        // R16-R31: every core-local family with REX operands, SEP, SEX
        // and SPSEL above R15, traps, and SKIP over REX bodies.  The
        // emulator's microcore ran the same bytes for the expected state.
        // ============================================================
        $display("Test REX: R16-R31 program against the emulator");
        clear_mem;
        $readmemh("micro_rex_program.hex", mem);
        $readmemh("micro_rex_expected.hex", rex_expected);
        reset_cpu;
        wait_halt(200000);
        check_rex_state("REX program");

        // ============================================================
        // A prefix and its body are one instruction.  An IPI raised while
        // REX.N is latched waits for INC R20 to finish: the handler's
        // INC R6 stays INC R6, and the body keeps its prefix.
        // ============================================================
        $display("Test prefix: an interrupt waits for the prefixed body");
        clear_mem;
        mem[16'h000] = 8'h60; mem[16'h001] = 8'hF0; mem[16'h002] = 8'h10; // LDI R15,0x10
        mem[16'h003] = 8'h68; mem[16'h004] = 8'hF8;                       // LSLI R15,8
        mem[16'h005] = 8'hF4;                                              // REX.N
        mem[16'h006] = 8'h14;                                              //   INC R20
        mem[16'h007] = 8'h02;                                              // HALT
        install_vector(IRQX_IPI, 8'h80);
        mem[16'h080] = 8'h16;                                              // INC R6
        mem[16'h081] = 8'h04;                                              // RTI
        reset_cpu;
        // Sample between clock edges, so the IPI is stable before the
        // edge on which the fetch state would first see it.
        for (i = 0; i < 200 && !u_cpu.ext_active; i = i + 1)
            @(negedge clk);
        irq_ipi = 1'b1;
        for (i = 0; i < 400 && u_cpu.ivec_id != IRQX_IPI; i = i + 1)
            @(negedge clk);
        irq_ipi = 1'b0;
        wait_halt(2000);
        check_reg(20, 64'd1, "prefixed INC R20 completes");
        check_reg(6, 64'd1, "handler INC R6 has no prefix");
        check_reg(4, 64'd0, "body keeps its prefix (R4)");
        check_reg(22, 64'd0, "handler leaves R22");

        // A second modifier prefix is illegal: it traps after its own byte,
        // and the instruction after it runs without either prefix.
        $display("Test prefix: a second modifier prefix traps");
        clear_mem;
        mem[16'h000] = 8'h60; mem[16'h001] = 8'hF0; mem[16'h002] = 8'h10; // LDI R15,0x10
        mem[16'h003] = 8'h68; mem[16'h004] = 8'hF8;                       // LSLI R15,8
        mem[16'h005] = 8'hF1;                                              // REX.S
        mem[16'h006] = 8'hF4;                                              // REX.N: traps
        mem[16'h007] = 8'h15;                                              // INC R5
        mem[16'h008] = 8'h02;                                              // HALT
        install_vector(IRQX_ILLEGAL_OP, 8'h80);
        mem[16'h080] = 8'h16;                                              // INC R6
        mem[16'h081] = 8'h04;                                              // RTI
        reset_cpu;
        wait_halt(2000);
        check_reg(6, 64'd1, "double prefix traps once");
        check_reg(5, 64'd1, "INC after the trap is INC R5");
        check_reg(21, 64'd0, "INC after the trap leaves R21");
        check_reg(3, 64'h09, "double prefix resumes after it");

        // ============================================================
        // A stripped instruction traps after its whole encoding, as the
        // emulator's microcore does: MEMALU, IO, SEQ, GLO, EXT.STRING and
        // a reserved SHA sub-op each return past themselves, so the
        // handler's RTI moves on and runs six times.
        // ============================================================
        $display("Test stripped instructions: traps return past them");
        clear_mem;
        mem[16'h000] = 8'h60; mem[16'h001] = 8'hF0; mem[16'h002] = 8'h10; // LDI R15,0x10
        mem[16'h003] = 8'h68; mem[16'h004] = 8'hF8;                       // LSLI R15,8
        mem[16'h005] = 8'h80;                                              // LDX (MEMALU)
        mem[16'h006] = 8'h91;                                              // OUT 1 (IO)
        mem[16'h007] = 8'h09;                                              // SEQ
        mem[16'h008] = 8'h6C; mem[16'h009] = 8'h10;                       // GLO R1
        mem[16'h00A] = 8'hF9; mem[16'h00B] = 8'h00; mem[16'h00C] = 8'h12; // CMOVE R1,R2
        mem[16'h00D] = 8'hFB; mem[16'h00E] = 8'h17;                       // reserved SHA
        mem[16'h00F] = 8'h17;                                              // INC R7
        mem[16'h010] = 8'h02;                                              // HALT
        install_vector(IRQX_ILLEGAL_OP, 8'h80);
        mem[16'h080] = 8'h16;                                              // INC R6
        mem[16'h081] = 8'h04;                                              // RTI
        reset_cpu;
        wait_halt(5000);
        check_reg(6, 64'd6, "six stripped instructions trap");
        check_reg(7, 64'd1, "execution continues after them");
        check_reg(3, 64'h11, "stripped traps end at HALT");

        // ROLI rotates all 64 bits: bit 63 comes round to bit 3.
        $display("Test ROLI: a 64-bit rotate");
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'h00; mem[2] = 8'h01;   // LDI R0, 1
        mem[3] = 8'h61; mem[4] = 8'h00; mem[5] = 8'h00;
        mem[6] = 8'h80;                                     // LHI R0, 0x8000
        mem[7] = 8'h6B; mem[8] = 8'h04;                    // ROLI R0, 4
        mem[9] = 8'h02;                                     // HALT
        reset_cpu;
        wait_halt(500);
        check_reg(0, 64'h18, "ROLI 4 rotates 64 bits");

        // ============================================================
        // A fetch fault retires none of the instruction
        // (docs/isa-reference.md, Trap Entry Sequence): with REX.N latched,
        // a fault on its body's byte saves the prefix's address, the
        // handler's INC R6 runs on R6, and RTI retries REX.N INC R20 whole.
        // One injected fault; the handler is INC R6; RTI.
        // ============================================================
        $display("Test: fetch fault on a prefixed body retries the prefix");
        clear_mem;
        mem[0] = 8'h01; mem[1] = 8'h01; mem[2] = 8'h01;    // NOP x3
        mem[3] = 8'hF4;                                     // REX.N
        mem[4] = 8'h14;                                     // INC R20
        mem[5] = 8'h02;                                     // HALT
        install_vector(IRQX_BUS, 8'h40);
        mem[8'h40] = 8'h16;                                 // INC R6
        mem[8'h41] = 8'h04;                                 // RTI
        bus_fault_enable = 1'b1;
        bus_fault_once = 1'b1;
        bus_fault_addr = 64'h4;
        bus_fault_wen = 1'b0;
        reset_cpu;
        @(negedge clk);
        u_cpu.R[15] = 64'h80;
        wait_halt(2000);
        bus_fault_enable = 1'b0;
        bus_fault_once = 1'b0;
        check_mem_qword_le(13'h070, 64'd3,
                           "fetch fault saves the prefix");
        check_reg(6, 64'd1, "handler INC R6 runs unprefixed");
        check_reg(22, 64'd0, "handler leaves R22");
        check_reg(20, 64'd1, "retry runs REX.N INC R20");
        check_reg(4, 64'd0, "retry never runs INC R4");

        // A taken SKIP whose lookahead faults saves the SKIP's own address,
        // and RTI runs the SKIP again, so the instruction after it is still
        // skipped.
        $display("Test: fetch fault in a SKIP lookahead retries the SKIP");
        clear_mem;
        mem[0] = 8'h77; mem[1] = 8'h88;                     // CMP R8, R8: Z=1
        mem[2] = 8'hF6; mem[3] = 8'h31;                     // SKIP.EQ
        mem[4] = 8'h15;                                     // INC R5 (skipped)
        mem[5] = 8'h17;                                     // INC R7
        mem[6] = 8'h02;                                     // HALT
        install_vector(IRQX_BUS, 8'h40);
        mem[8'h40] = 8'h16;                                 // INC R6
        mem[8'h41] = 8'h04;                                 // RTI
        bus_fault_enable = 1'b1;
        bus_fault_once = 1'b1;
        bus_fault_addr = 64'h4;
        bus_fault_wen = 1'b0;
        reset_cpu;
        @(negedge clk);
        u_cpu.R[15] = 64'h80;
        wait_halt(2000);
        bus_fault_enable = 1'b0;
        bus_fault_once = 1'b0;
        check_mem_qword_le(13'h070, 64'd2,
                           "SKIP lookahead fault saves SKIP");
        check_reg(6, 64'd1, "SKIP fault handler ran once");
        check_reg(5, 64'd0, "retried SKIP still skips");
        check_reg(7, 64'd1, "SKIP retry reaches the marker");

        // ============================================================
        // STXD's post-decrement belongs to its own store: a TRAP after it
        // pushes its frame without moving R(X) again.
        // ============================================================
        $display("Test: STXD then TRAP moves R(X) once");
        clear_mem;
        mem[0] = 8'h60; mem[1] = 8'h20; mem[2] = 8'hC0;    // LDI R2, 0xC0
        mem[3] = 8'h60; mem[4] = 8'h10; mem[5] = 8'h77;    // LDI R1, 0x77
        mem[6] = 8'h55; mem[7] = 8'h10;                    // STXD R1
        mem[8] = 8'h0F;                                    // TRAP
        mem[9] = 8'h02;                                    // HALT
        install_vector(IRQX_SW_TRAP, 8'h40);
        mem[8'h40] = 8'h02;                                // handler: HALT
        reset_cpu;
        @(negedge clk);
        u_cpu.R[15] = 64'h80;
        wait_halt(2000);
        check_reg(2, 64'hB8, "STXD then TRAP moves R(X) once");
        check_mem_qword_le(13'h0C0, 64'h77, "STXD stores R1");

        // ============================================================
        // Summary
        // ============================================================
        $display("--------------------------------------------");
        $display("Micro-Core: %0d passed, %0d failed", pass, fail);
        $display("--------------------------------------------");
        if (fail != 0) begin
            $display("FAIL");
            $fatal(1, "tb_cpu_micro failed");
        end else begin
            $display("ALL PASS");
        end
        $finish;
    end

endmodule
