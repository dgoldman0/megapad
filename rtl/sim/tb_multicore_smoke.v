// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_multicore_smoke.v — Quad-Core Multi-Core Smoke Tests
// ============================================================================
//
// Tests 4 CPU cores sharing a single memory subsystem via the bus arbiter.
// No peripherals — focuses on multi-core correctness:
//
//   1. All cores boot and execute to HALT
//   2. Each core reads its own core_id via CSR
//   3. Per-core register independence (no cross-contamination)
//   4. Shared memory coherence (core 0 writes, core 1 reads back)
//   5. IPI wakeup: core 0 sends IPI, core 1 wakes from HALT
//   6. Simultaneous memory access (all 4 cores INC to different addresses)
//   7. Boot protocol: core 0 runs, cores 1-3 HALT based on core_id check
//

`timescale 1ns / 1ps
`include "mp64_pkg.vh"

module tb_multicore_smoke;

    // ========================================================================
    // Clock / Reset
    // ========================================================================
    reg clk, rst_n;
    initial clk = 0;
    always #5 clk = ~clk;

    // ========================================================================
    // Shared 1-cycle BRAM model (16 KiB, 64-bit)
    // Simplified from mp64_memory: Port B only, 64-bit, no tile port.
    // ========================================================================
    reg [63:0] mem_array [0:2047];   // 16 KiB = 2048 × 64-bit

    wire        mem_req;
    wire [63:0] mem_addr;
    wire [63:0] mem_wdata;
    wire        mem_wen;
    wire [1:0]  mem_size;
    reg  [63:0] mem_rdata;
    reg         mem_ack;

    always @(posedge clk or negedge rst_n) begin
        if (!rst_n) begin
            mem_ack   <= 1'b0;
            mem_rdata <= 64'd0;
        end else begin
            mem_ack <= 1'b0;
            if (mem_req) begin
                mem_ack <= 1'b1;
                if (mem_wen) begin
                    case (mem_size)
                        BUS_BYTE: begin
                            // Read-modify-write for byte
                            mem_array[mem_addr[13:3]][{mem_addr[2:0], 3'b000} +: 8]
                                <= mem_wdata[7:0];
                        end
                        BUS_DWORD:
                            mem_array[mem_addr[13:3]] <= mem_wdata;
                        default:
                            mem_array[mem_addr[13:3]] <= mem_wdata;
                    endcase
                end
                // Byte-extract for reads (matches real mp64_memory)
                case (mem_size)
                    BUS_BYTE:
                        mem_rdata <= {56'd0,
                            mem_array[mem_addr[13:3]][{mem_addr[2:0], 3'b000} +: 8]};
                    default:
                        mem_rdata <= mem_array[mem_addr[13:3]];
                endcase
            end
        end
    end

    // ========================================================================
    // MMIO stub — returns CSR-like data for sysinfo, else 0
    // ========================================================================
    wire        mmio_req;
    wire [11:0] mmio_addr;
    wire [63:0] mmio_wdata;
    wire        mmio_wen;
    wire [1:0]  mmio_size;
    reg  [63:0] mmio_rdata;
    reg         mmio_ack;

    always @(*) begin
        mmio_rdata = 64'd0;
        mmio_ack   = 1'b1;
    end

    // ========================================================================
    // Bus Arbiter (4 CPUs → memory + MMIO)
    // ========================================================================
    wire [MP64_NUM_CORES_DEFAULT-1:0]        cpu_bus_valid;
    wire [MP64_NUM_CORES_DEFAULT*64-1:0]     cpu_bus_addr;
    wire [MP64_NUM_CORES_DEFAULT*64-1:0]     cpu_bus_wdata;
    wire [MP64_NUM_CORES_DEFAULT-1:0]        cpu_bus_wen;
    wire [MP64_NUM_CORES_DEFAULT*2-1:0]      cpu_bus_size;
    wire [MP64_NUM_CORES_DEFAULT*64-1:0]     cpu_bus_rdata;
    wire [MP64_NUM_CORES_DEFAULT-1:0]        cpu_bus_ready;

    mp64_bus u_bus (
        .clk       (clk),
        .rst_n     (rst_n),
        .cpu_valid (cpu_bus_valid),
        .cpu_addr  (cpu_bus_addr),
        .cpu_wdata (cpu_bus_wdata),
        .cpu_wen   (cpu_bus_wen),
        .cpu_size  (cpu_bus_size),
        .cpu_rdata (cpu_bus_rdata),
        .cpu_ready (cpu_bus_ready),
        .mem_req   (mem_req),
        .mem_addr  (mem_addr),
        .mem_wdata (mem_wdata),
        .mem_wen   (mem_wen),
        .mem_size  (mem_size),
        .mem_rdata (mem_rdata),
        .mem_ack   (mem_ack),
        .mem_resp_code(BUS_RESP_OK),
        .mmio_req  (mmio_req),
        .mmio_addr (mmio_addr),
        .mmio_wdata(mmio_wdata),
        .mmio_wen  (mmio_wen),
        .mmio_size (mmio_size),
        .mmio_rdata(mmio_rdata),
        .mmio_ack  (mmio_ack)
    );

    // ========================================================================
    // Mailbox (for IPI tests)
    // ========================================================================
    wire [MP64_NUM_CORES_DEFAULT-1:0] ipi_lines;

    // IPI stub: no mailbox module needed for basic tests.
    // For TEST 5 (IPI wakeup), we'll drive ipi_lines manually.
    reg [MP64_NUM_CORES_DEFAULT-1:0] ipi_manual;
    assign ipi_lines = ipi_manual;

    // ========================================================================
    // Mailbox on the cores' CSR path, with one chiplet port (ID 16)
    // ========================================================================
    // The cores reach it through CSR MBOX and IPIACK alone.  Its IPI lines
    // stay off the cores, so a pending signal never interrupts a test
    // program; the tests read the lines directly.  It has a reset of its
    // own, so its state survives from one test program to the next.
    reg         mbox_rst_n;
    wire [MP64_NUM_CORES_DEFAULT-1:0]    mb_csr_wen;
    wire [MP64_NUM_CORES_DEFAULT*8-1:0]  mb_csr_addr;
    wire [MP64_NUM_CORES_DEFAULT*64-1:0] mb_csr_wdata;
    wire [MP64_NUM_CORES_DEFAULT*64-1:0] mb_csr_rdata;
    // The mailbox has a line for each of the sixteen cores; this bench
    // builds the four full cores.
    wire [15:0]                          mb_ipi_all;
    wire [15:0]                          mb_ef_all;
    wire [MP64_NUM_CORES_DEFAULT-1:0]    mb_ipi =
        mb_ipi_all[MP64_NUM_CORES_DEFAULT-1:0];
    wire [MP64_NUM_CORES_DEFAULT-1:0]    mb_ef =
        mb_ef_all[MP64_NUM_CORES_DEFAULT-1:0];
    reg         mb_port_send, mb_port_take;
    reg  [7:0]  mb_port_dst, mb_port_src;
    wire        mb_port_db_valid;
    wire [7:0]  mb_port_db_src;

    mp64_mailbox #(
        .N_CORES(MP64_NUM_CORES_DEFAULT), .N_GLOBAL_CORES(16),
        .N_PORTS(1), .PORT_ID_BASE(8'd16)
    ) u_mbox (
        .clk(clk), .rst_n(mbox_rst_n),
        .req(1'b0), .addr(12'd0), .wdata(8'd0), .wen(1'b0),
        .rdata(), .ack(),
        .requester_valid(1'b0), .requester_id(8'd0),
        .ipi_out(mb_ipi_all),
        .csr_ipi_wen(mb_csr_wen), .csr_ipi_addr(mb_csr_addr),
        .csr_ipi_wdata(mb_csr_wdata), .csr_ipi_rdata(mb_csr_rdata),
        .port_send_valid(mb_port_send), .port_send_dst(mb_port_dst),
        .port_take_valid(mb_port_take), .port_take_src(mb_port_src),
        .port_db_valid(mb_port_db_valid), .port_db_src(mb_port_db_src),
        .ef_out(mb_ef_all)
    );

    // ========================================================================
    // 4 × CPU cores (generate block)
    // ========================================================================
    // Each core has its own CSR + MEX stubs (no tile engines)
    genvar c;
    generate
        for (c = 0; c < MP64_NUM_CORES_DEFAULT; c = c + 1) begin : core
            // CSR stubs — return 0
            wire        csr_wen;
            wire [7:0]  csr_addr;
            wire [63:0] csr_wdata;
            reg  [63:0] csr_rdata;
            always @(*) csr_rdata = 64'd0;
            assign mb_csr_wen[c]            = csr_wen;
            assign mb_csr_addr[c*8 +: 8]    = csr_addr;
            assign mb_csr_wdata[c*64 +: 64] = csr_wdata;

            // MEX stubs
            wire        mex_valid;
            wire [1:0]  mex_ss, mex_op;
            wire [2:0]  mex_funct;
            wire [63:0] mex_gpr_val;
            wire [7:0]  mex_imm8;

            // MEX ext stubs
            wire [3:0]  mex_ext_mod;
            wire        mex_ext_active;

            // I-cache wires
            wire [63:0] ic_fetch_addr, ic_fetch_data, ic_inv_addr;
            wire        ic_fetch_req, ic_fetch_hit, ic_fetch_stall;
            wire        ic_enabled, ic_inv_all, ic_inv_line;
            wire [6:0]  ic_inv_size;
            wire        ic_bus_valid;
            wire [63:0] ic_bus_addr;
            wire        ic_bus_wen;
            wire [1:0]  ic_bus_size;
            wire [63:0] ic_stat_hits, ic_stat_misses;

            // I-cache refill memory port (DWORD reads from shared mem)
            reg  [63:0] ic_bus_rdata;
            reg         ic_bus_ready;
            always @(posedge clk) begin
                ic_bus_ready <= 1'b0;
                ic_bus_rdata <= 64'd0;
                if (ic_bus_valid) begin
                    ic_bus_ready <= 1'b1;
                    ic_bus_rdata <= mem_array[ic_bus_addr[13:3]];
                end
            end

            mp64_icache u_icache (
                .clk        (clk),
                .rst       (~rst_n),
                .enabled    (ic_enabled),
                .fetch_addr (ic_fetch_addr),
                .fetch_valid(ic_fetch_req),
                .fetch_data (ic_fetch_data),
                .fetch_hit  (ic_fetch_hit),
                .fetch_stall(ic_fetch_stall),
                .inv_all    (ic_inv_all),
                .inv_line   (ic_inv_line),
                .inv_addr   (ic_inv_addr),
                .inv_size   (ic_inv_size),
                .bus_valid  (ic_bus_valid),
                .bus_addr   (ic_bus_addr),
                .bus_rdata  (ic_bus_rdata),
                .bus_ready  (ic_bus_ready),
                .bus_error  (1'b0),
                .bus_wen    (ic_bus_wen),
                .bus_size   (ic_bus_size),
                .stat_hits  (ic_stat_hits),
                .stat_misses(ic_stat_misses)
            );

            mp64_cpu u_cpu (
                .clk        (clk),
                .rst        (~rst_n),
                .core_id    (c[MP64_CORE_ID_BITS-1:0]),

                // I-cache interface
                .icache_addr    (ic_fetch_addr),
                .icache_req     (ic_fetch_req),
                .icache_data    (ic_fetch_data),
                .icache_hit     (ic_fetch_hit),
                .icache_stall   (ic_fetch_stall),
                .icache_error   (1'b0),
                .icache_error_addr(64'd0),
                .icache_enabled (ic_enabled),
                .icache_inv_all (ic_inv_all),
                .icache_inv_line(ic_inv_line),
                .icache_inv_addr(ic_inv_addr),
                .icache_inv_size(ic_inv_size),

                .bus_valid  (cpu_bus_valid[c]),
                .bus_addr   (cpu_bus_addr [c*64 +: 64]),
                .bus_wdata  (cpu_bus_wdata[c*64 +: 64]),
                .bus_wen    (cpu_bus_wen  [c]),
                .bus_size   (cpu_bus_size [c*2  +: 2]),
                .bus_rdata  (cpu_bus_rdata[c*64 +: 64]),
                .bus_ready  (cpu_bus_ready[c]),
                .bus_error  (1'b0),
                .csr_wen    (csr_wen),
                .csr_addr   (csr_addr),
                .csr_wdata  (csr_wdata),
                .csr_rdata  (csr_rdata),
                .legacy_acc_state(256'd0),
                .legacy_acc_wen(),
                .legacy_acc_wdata(),
                .mex_valid  (mex_valid),
                .mex_ss     (mex_ss),
                .mex_op     (mex_op),
                .mex_funct  (mex_funct),
                .mex_funct_byte(),
                .mex_gpr_val(mex_gpr_val),
                .mex_imm8   (mex_imm8),
                .mex_ext_mod(mex_ext_mod),
                .mex_ext_active(mex_ext_active),
                .mex_done   (1'b0),
                .mex_zero_valid(1'b0),
                .mex_zero(1'b0),
                .mex_busy   (1'b0),
                .mex_fault  (MEX_FAULT_NONE),
                .mex_fault_addr(64'd0),
                .mex_stall_cycle(1'b0),
                .perf_extmem_word(1'b0),
                .tile_caller_id(),
                .tile_priv  (),
                .tile_mpu_base(),
                .tile_mpu_limit(),
                .tile_mpu_enabled(),
                .tile_allow_cluster_spad(),
                .tacc_status(64'h0000_0000_001F_0000),
                .tacc_ctl_valid(),
                .tacc_ctl_wdata(),
                .tacc_ctl_done(1'b1),
                .tacc_ctl_fault(MEX_FAULT_NONE),
                .irq_timer  (1'b0),
                .irq_uart   (1'b0),
                .irq_nic    (1'b0),
                .irq_ipi    (ipi_lines[c]),
                .ipi_pending(mb_csr_rdata[c*64 +: 64]),
                .icache_stat_hits  (ic_stat_hits),
                .icache_stat_misses(ic_stat_misses),
                .mem_size_bytes(64'd16384),
                .ef_flags   ({3'b000, mb_ef[c]})
            );
        end
    endgenerate

    // Convenience aliases for accessing core state
    `define CORE0 core[0].u_cpu
    `define CORE1 core[1].u_cpu
    `define CORE2 core[2].u_cpu
    `define CORE3 core[3].u_cpu

    // ========================================================================
    // Test helpers
    // ========================================================================
    integer pass_cnt, fail_cnt;
    integer i, j;

    task hold_reset;
    begin
        rst_n = 0;
        ipi_manual = {MP64_NUM_CORES_DEFAULT{1'b0}};
        for (i = 0; i < 2048; i = i + 1)
            mem_array[i] = 64'd0;
        repeat (5) @(posedge clk);
    end
    endtask

    task release_reset;
    begin
        rst_n = 1;
        repeat (2) @(posedge clk);
    end
    endtask

    // Wait for a specific core to reach HALT state (cpu_state == 7)
    task wait_core_halt;
        input [1:0]  cid;
        input integer max_cycles;
        integer cyc;
        reg [3:0] st;
    begin
        cyc = 0;
        st  = 4'd0;
        while (st != 4'd7 && cyc < max_cycles) begin
            @(posedge clk);
            case (cid)
                2'd0: st = `CORE0.cpu_state;
                2'd1: st = `CORE1.cpu_state;
                2'd2: st = `CORE2.cpu_state;
                2'd3: st = `CORE3.cpu_state;
            endcase
            cyc = cyc + 1;
        end
        if (cyc >= max_cycles)
            $display("  TIMEOUT: core %0d did not HALT after %0d cycles", cid, max_cycles);
    end
    endtask

    // Wait for ALL cores to reach HALT
    task wait_all_halt;
        input integer max_cycles;
        integer cyc;
        reg [3:0] done;
    begin
        cyc  = 0;
        done = 4'b0000;
        while (done != 4'b1111 && cyc < max_cycles) begin
            @(posedge clk);
            if (`CORE0.cpu_state == 4'd7) done[0] = 1'b1;
            if (`CORE1.cpu_state == 4'd7) done[1] = 1'b1;
            if (`CORE2.cpu_state == 4'd7) done[2] = 1'b1;
            if (`CORE3.cpu_state == 4'd7) done[3] = 1'b1;
            cyc = cyc + 1;
        end
        if (cyc >= max_cycles)
            $display("  TIMEOUT: not all cores halted  (done=4'b%b, %0d cyc)", done, max_cycles);
    end
    endtask

    task check_reg;
        input [1:0]  cid;
        input [3:0]  rn;
        input [63:0] expected;
        reg [63:0]   actual;
    begin
        case (cid)
            2'd0: actual = `CORE0.R[rn];
            2'd1: actual = `CORE1.R[rn];
            2'd2: actual = `CORE2.R[rn];
            2'd3: actual = `CORE3.R[rn];
        endcase
        if (actual === expected) begin
            $display("  PASS: core%0d.R%0d = 0x%h", cid, rn, actual);
            pass_cnt = pass_cnt + 1;
        end else begin
            $display("  FAIL: core%0d.R%0d = 0x%h  (expected 0x%h)", cid, rn, actual, expected);
            fail_cnt = fail_cnt + 1;
        end
    end
    endtask

    task check_true;
        input         cond;
        input [255:0] label;
    begin
        if (cond) begin
            $display("  PASS: %0s", label);
            pass_cnt = pass_cnt + 1;
        end else begin
            $display("  FAIL: %0s", label);
            fail_cnt = fail_cnt + 1;
        end
    end
    endtask

    // Load a byte into memory.  mem_array is 64-bit wide; we need to
    // pack bytes into the correct position within each 64-bit word.
    task load_byte;
        input [15:0] byte_addr;
        input [7:0]  data;
        reg [12:0] word_idx;
        reg [2:0]  byte_off;
    begin
        word_idx = byte_addr[15:3];
        byte_off = byte_addr[2:0];
        mem_array[word_idx][{byte_off, 3'b000} +: 8] = data;
    end
    endtask

    // ========================================================================
    // Test cases
    // ========================================================================
    initial begin
        $dumpfile("tb_multicore_smoke.vcd");
        $dumpvars(0, tb_multicore_smoke);

        pass_cnt = 0;
        fail_cnt = 0;
        mbox_rst_n = 1'b0;
        mb_port_send = 1'b0; mb_port_take = 1'b0;
        mb_port_dst = 8'd0;  mb_port_src = 8'd0;
        #12 mbox_rst_n = 1'b1;

        // ================================================================
        // TEST 1 — All 4 cores boot and execute NOP + HALT
        // ================================================================
        // Program: NOP; HALT  (bytes: 0x01, 0x02)
        // All cores fetch from address 0x0000 on reset.
        // ================================================================
        $display("\n=== TEST 1: All 4 cores boot to HALT ===");
        hold_reset;
        load_byte(16'h0000, 8'h01);  // NOP
        load_byte(16'h0001, 8'h02);  // HALT
        release_reset;

        wait_all_halt(5000);

        // All cores should have reached HALT (PC = 2)
        check_true(`CORE0.cpu_state == 4'd7, "core0 halted");
        check_true(`CORE1.cpu_state == 4'd7, "core1 halted");
        check_true(`CORE2.cpu_state == 4'd7, "core2 halted");
        check_true(`CORE3.cpu_state == 4'd7, "core3 halted");

        // ================================================================
        // TEST 2 — Each core knows its core_id (via CSR)
        // ================================================================
        // We can't test CSRR via program easily (requires CSR family decode),
        // but we CAN verify the core_id input is correctly wired.
        // ================================================================
        $display("\n=== TEST 2: Core ID wiring ===");
        check_true(`CORE0.core_id == 2'd0, "core0 id=0");
        check_true(`CORE1.core_id == 2'd1, "core1 id=1");
        check_true(`CORE2.core_id == 2'd2, "core2 id=2");
        check_true(`CORE3.core_id == 2'd3, "core3 id=3");

        // ================================================================
        // TEST 3 — Per-core register independence
        // ================================================================
        // Program: INC R0; INC R0; INC R0; HALT
        // All 4 cores run this.  Each should have R0=3 independently.
        // ================================================================
        $display("\n=== TEST 3: Register independence ===");
        hold_reset;
        load_byte(16'h0000, 8'h10);  // INC R0
        load_byte(16'h0001, 8'h10);  // INC R0
        load_byte(16'h0002, 8'h10);  // INC R0
        load_byte(16'h0003, 8'h02);  // HALT
        release_reset;

        wait_all_halt(5000);

        check_reg(2'd0, 4'd0, 64'd3);
        check_reg(2'd1, 4'd0, 64'd3);
        check_reg(2'd2, 4'd0, 64'd3);
        check_reg(2'd3, 4'd0, 64'd3);

        // ================================================================
        // TEST 4 — Shared memory coherence
        // ================================================================
        // All cores execute the same program:
        //   LDI R0, <core_id_dependent_val>  (impossible without CSR)
        //
        // Instead: all cores write INC to address 0x100 (memory ALU).
        // We can test this indirectly: pre-load value at 0x100,
        // then read it back after all cores execute an LDI + HALT.
        //
        // Simpler: just verify the memory model works by checking that
        // all cores reading the same address see the same data.
        // Program: LDI R0, 0x99; HALT
        // ================================================================
        $display("\n=== TEST 4: All cores see same program ===");
        hold_reset;
        load_byte(16'h0000, 8'h60);  // LDI
        load_byte(16'h0001, 8'h00);  // R0
        load_byte(16'h0002, 8'h99);  // imm8 = 0x99
        load_byte(16'h0003, 8'h02);  // HALT
        release_reset;

        wait_all_halt(5000);

        check_reg(2'd0, 4'd0, 64'h99);
        check_reg(2'd1, 4'd0, 64'h99);
        check_reg(2'd2, 4'd0, 64'h99);
        check_reg(2'd3, 4'd0, 64'h99);

        // ================================================================
        // TEST 5 — IPI wakeup from HALT
        // ================================================================
        // All cores execute: HALT immediately.
        // Then we assert IPI to core 1.  Core 1's HALT should wake up
        // and continue executing.  We put NOP + HALT after the first HALT.
        //
        // Program at 0x00: HALT (0x02)
        //         at 0x01: INC R0 (0x10)
        //         at 0x02: HALT (0x02)
        //
        // After IPI wakes core 1: core 1 continues at PC+1 = 0x01
        //   → INC R0 → HALT at 0x02
        //   → R0 should be 1
        // ================================================================
        $display("\n=== TEST 5: IPI wakeup ===");
        hold_reset;
        load_byte(16'h0000, 8'h02);  // HALT
        load_byte(16'h0001, 8'h10);  // INC R0
        load_byte(16'h0002, 8'h02);  // HALT
        release_reset;

        // All cores should halt at address 0
        wait_all_halt(5000);
        check_true(`CORE1.cpu_state == 4'd7, "core1 in HALT pre-IPI");

        // Assert IPI to core 1
        ipi_manual[1] = 1'b1;
        // Core 1 needs IRQ vectors set up for IPI to work properly.
        // Since we haven't set up an IVT, the CPU will try to vector
        // to the IVT base (default 0x0000) for IRQ.
        //
        // For this test, we verify the simpler behavior: HALT state
        // transitions out when irq_ipi is asserted.  The cpu_state
        // should leave HALT (state 7).

        // Wait a few cycles for core 1 to leave HALT
        begin : ipi_wait
            integer cyc;
            reg left_halt;
            left_halt = 1'b0;
            for (cyc = 0; cyc < 100; cyc = cyc + 1) begin
                @(posedge clk);
                if (`CORE1.cpu_state != 4'd7) begin
                    left_halt = 1'b1;
                    cyc = 100;
                end
            end
            check_true(left_halt, "core1 left HALT on IPI");
        end

        // Deassert IPI
        ipi_manual[1] = 1'b0;

        // Other cores should still be halted
        check_true(`CORE0.cpu_state == 4'd7, "core0 still halted");
        check_true(`CORE2.cpu_state == 4'd7, "core2 still halted");
        check_true(`CORE3.cpu_state == 4'd7, "core3 still halted");

        // ================================================================
        // TEST 6 — Concurrent execution (different programs at different addrs)
        // ================================================================
        // We can't easily have 4 different programs (all start at PC=0).
        // Instead, all 4 cores run: LDI R1, 0x55; LDI R2, 0xAA; HALT
        // This tests concurrent multi-byte fetches through the arbiter.
        // ================================================================
        $display("\n=== TEST 6: Concurrent multi-byte fetch ===");
        hold_reset;
        load_byte(16'h0000, 8'h60);  // LDI
        load_byte(16'h0001, 8'h10);  // R1
        load_byte(16'h0002, 8'h55);  // imm8 = 0x55
        load_byte(16'h0003, 8'h60);  // LDI
        load_byte(16'h0004, 8'h20);  // R2
        load_byte(16'h0005, 8'hAA);  // imm8 = 0xAA
        load_byte(16'h0006, 8'h02);  // HALT
        release_reset;

        wait_all_halt(10000);

        // All cores should have R1=0x55, R2=0xAA
        check_reg(2'd0, 4'd1, 64'h55);
        check_reg(2'd0, 4'd2, 64'hAA);
        check_reg(2'd1, 4'd1, 64'h55);
        check_reg(2'd1, 4'd2, 64'hAA);
        check_reg(2'd2, 4'd1, 64'h55);
        check_reg(2'd2, 4'd2, 64'hAA);
        check_reg(2'd3, 4'd1, 64'h55);
        check_reg(2'd3, 4'd2, 64'hAA);

        // ================================================================
        // TEST 7 — Bus arbiter round-robin observed via timing
        // ================================================================
        // Run a longer program on all 4 cores and verify all complete.
        // Program: INC R0 ×10, HALT
        // With 4 cores contending, each INC takes more cycles but all
        // must eventually complete.
        // ================================================================
        $display("\n=== TEST 7: 4-core contention stress ===");
        hold_reset;
        for (j = 0; j < 10; j = j + 1)
            load_byte(j[15:0], 8'h10);  // INC R0
        load_byte(16'h000A, 8'h02);     // HALT
        release_reset;

        wait_all_halt(20000);

        check_reg(2'd0, 4'd0, 64'd10);
        check_reg(2'd1, 4'd0, 64'd10);
        check_reg(2'd2, 4'd0, 64'd10);
        check_reg(2'd3, 4'd0, 64'd10);

        // ================================================================
        // TEST 8 — Boot protocol differentiation (core_id wiring)
        // ================================================================
        // Since CSR_COREID returns core_id via the CSR read path,
        // and we've already verified the wiring (TEST 2), here we
        // verify that all cores can run the same ALU program and get
        // deterministic results even under bus contention.
        //
        // Program: LDI R0, 0x11; LDI R1, 0x22; ADD R0, R1; HALT
        //   R0 should be 0x33 on all cores
        // ================================================================
        $display("\n=== TEST 8: ALU under contention ===");
        hold_reset;
        load_byte(16'h0000, 8'h60); load_byte(16'h0001, 8'h00); load_byte(16'h0002, 8'h11);
        load_byte(16'h0003, 8'h60); load_byte(16'h0004, 8'h10); load_byte(16'h0005, 8'h22);
        load_byte(16'h0006, 8'h70); load_byte(16'h0007, 8'h01);  // ADD R0, R1
        load_byte(16'h0008, 8'h02);  // HALT
        release_reset;

        wait_all_halt(10000);

        check_reg(2'd0, 4'd0, 64'h33);
        check_reg(2'd1, 4'd0, 64'h33);
        check_reg(2'd2, 4'd0, 64'h33);
        check_reg(2'd3, 4'd0, 64'h33);

        // ================================================================
        // TEST 10 — The mailbox by CSR: a core signals a core
        // ================================================================
        // Every core runs: LDI R1, 2; CSRW MBOX, R1; HALT.  Cores 0, 1 and 3
        // signal core 2, and core 2's signal to itself is ignored.
        $display("\n=== TEST 10: CSR MBOX send ===");
        hold_reset;
        load_byte(16'h0000, 8'h60); load_byte(16'h0001, 8'h10);
        load_byte(16'h0002, 8'h02);                     // LDI R1, 2
        load_byte(16'h0003, 8'hD9); load_byte(16'h0004, 8'h22); // CSRW MBOX
        load_byte(16'h0005, 8'h02);                     // HALT
        release_reset;
        wait_all_halt(5000);
        check_true(mb_ipi == 4'b0100, "CSR sends raise core 2's IPI line alone");
        check_true(mb_csr_rdata[2*64 +: 64] == 64'hB,
                   "core 2's mask holds cores 0, 1 and 3");
        check_true(mb_ef == 4'b0000, "a core's signal raises no external flag");

        // ================================================================
        // TEST 11 — The mailbox by CSR: read the mask, then acknowledge
        // ================================================================
        // R3 is the program counter and R2 the X register after reset, so
        // these programs keep their data in R1, R5, R6 and R7.
        $display("\n=== TEST 11: CSR MBOX read and IPIACK ===");
        hold_reset;
        load_byte(16'h0000, 8'hD5); load_byte(16'h0001, 8'h22); // CSRR R5, MBOX
        load_byte(16'h0002, 8'h02);
        release_reset;
        wait_all_halt(5000);
        check_reg(2'd2, 4'd5, 64'hB);
        check_reg(2'd0, 4'd5, 64'h0);

        hold_reset;
        load_byte(16'h0000, 8'h60); load_byte(16'h0001, 8'h10);
        load_byte(16'h0002, 8'h00);                     // LDI R1, 0
        load_byte(16'h0003, 8'hD9); load_byte(16'h0004, 8'h23); // CSRW IPIACK
        load_byte(16'h0005, 8'h60); load_byte(16'h0006, 8'h10);
        load_byte(16'h0007, 8'h01);                     // LDI R1, 1
        load_byte(16'h0008, 8'hD9); load_byte(16'h0009, 8'h23);
        load_byte(16'h000A, 8'h60); load_byte(16'h000B, 8'h10);
        load_byte(16'h000C, 8'h03);                     // LDI R1, 3
        load_byte(16'h000D, 8'hD9); load_byte(16'h000E, 8'h23);
        load_byte(16'h000F, 8'hD5); load_byte(16'h0010, 8'h22); // CSRR R5, MBOX
        load_byte(16'h0011, 8'h02);
        release_reset;
        wait_all_halt(5000);
        check_reg(2'd2, 4'd5, 64'h0);
        check_true(mb_ipi == 4'b0000, "acknowledging by CSR lowers the IPI line");

        // ================================================================
        // TEST 12 — A core signals the chiplet port by CSR
        // ================================================================
        // Every core runs: LDI R7, 16; CSRW MBOX, R7; HALT.
        $display("\n=== TEST 12: CSR MBOX send to a chiplet port ===");
        hold_reset;
        load_byte(16'h0000, 8'h60); load_byte(16'h0001, 8'h70);
        load_byte(16'h0002, 8'h10);                     // LDI R7, 16
        load_byte(16'h0003, 8'hDF); load_byte(16'h0004, 8'h22); // CSRW MBOX
        load_byte(16'h0005, 8'h02);
        release_reset;
        wait_all_halt(5000);
        check_true(mb_port_db_valid && mb_port_db_src == 8'd0,
                   "the port has a doorbell pending, lowest source first");
        check_true(mb_ipi == 4'b0000, "no core's IPI line rises");
        for (i = 0; i < 4; i = i + 1) begin
            @(negedge clk);
            mb_port_take = 1'b1; mb_port_src = i[7:0];
            @(negedge clk);
            mb_port_take = 1'b0;
        end
        check_true(!mb_port_db_valid, "four deliveries empty the port");

        // ================================================================
        // TEST 13 — A chiplet's doorbell: external flag, branch, mask, ack
        // ================================================================
        // The port signals core 1.  Every core runs:
        //   00: BR.EF +4          taken where a chiplet has signalled
        //   02: LDI R6, 1 ; HALT
        //   06: LDI R6, 2 ; CSRR R5, MBOX ; LDI R7, 16 ; CSRW IPIACK, R7
        //       HALT
        $display("\n=== TEST 13: chiplet doorbell and BR.EF ===");
        hold_reset;
        @(negedge clk);
        mb_port_send = 1'b1; mb_port_dst = 8'd1;
        @(negedge clk);
        mb_port_send = 1'b0;
        check_true(mb_ef == 4'b0010 && mb_ipi == 4'b0010,
                   "the port's signal raises core 1's flag and IPI line");
        load_byte(16'h0000, 8'h3E); load_byte(16'h0001, 8'h04); // BR.EF +4
        load_byte(16'h0002, 8'h60); load_byte(16'h0003, 8'h60);
        load_byte(16'h0004, 8'h01);                     // LDI R6, 1
        load_byte(16'h0005, 8'h02);                     // HALT
        load_byte(16'h0006, 8'h60); load_byte(16'h0007, 8'h60);
        load_byte(16'h0008, 8'h02);                     // LDI R6, 2
        load_byte(16'h0009, 8'hD5); load_byte(16'h000A, 8'h22); // CSRR R5, MBOX
        load_byte(16'h000B, 8'h60); load_byte(16'h000C, 8'h70);
        load_byte(16'h000D, 8'h10);                     // LDI R7, 16
        load_byte(16'h000E, 8'hDF); load_byte(16'h000F, 8'h23); // CSRW IPIACK
        load_byte(16'h0010, 8'h02);                     // HALT
        release_reset;
        wait_all_halt(5000);
        check_reg(2'd1, 4'd6, 64'h2);
        check_reg(2'd0, 4'd6, 64'h1);
        check_reg(2'd3, 4'd6, 64'h1);
        check_reg(2'd1, 4'd5, 64'h1_0000);
        check_true(mb_ef == 4'b0000 && mb_ipi == 4'b0000,
                   "the core's acknowledgement by port ID clears both");

        // ================================================================
        // SUMMARY
        // ================================================================
        $display("\n========================================");
        $display("  Multi-Core Smoke Tests: %0d PASSED, %0d FAILED",
                 pass_cnt, fail_cnt);
        $display("========================================\n");

        if (fail_cnt > 0) $finish(1);
        $finish(0);
    end

    // Global timeout
    initial begin
        #10000000;  // 10 ms
        $display("GLOBAL TIMEOUT — aborting");
        $finish(1);
    end

endmodule
