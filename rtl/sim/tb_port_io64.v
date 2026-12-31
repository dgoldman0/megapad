// SPDX-FileCopyrightText: 2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_port_io64.v — 64-bit native & 8-bit EXT.IO8 bus-snooped Port I/O bench
// ============================================================================
//
// Verifies two layers:
//   Part A: Standalone mp64_bus single-arbitration snooped OUT/INP (64-bit
//           and 8-bit, single cpu_accept pulse, D-byte preservation, atomic
//           first-leg fault abort).
//   Part B: Full mp64_soc execution of 64-bit OUT/INP, F7 EXT.IO8 OUT.B,
//           7-bit per-port BRIDGE_CTRL (0x88E), byte+halfword CSR access,
//           EXT.SKIP over both 1-byte and 2-byte forms, and disabled-port
//           bus-fault isolation.
//
`timescale 1ns/1ps

`include "mp64_pkg.vh"

module tb_port_io64;

    reg clk, rst_n;
    initial clk = 1'b0;
    always #5 clk = ~clk;

    integer pass_count, fail_count;

    task check(input [383:0] label, input cond);
    begin
        if (cond) begin
            $display("  [PASS] %0s", label);
            pass_count = pass_count + 1;
        end else begin
            $display("  [FAIL] %0s", label);
            fail_count = fail_count + 1;
        end
    end
    endtask

    // ========================================================================
    // PART A: Standalone mp64_bus single-arbitration bus-snooping DUT
    // ========================================================================
    reg  [3:0]      b_cpu_valid;
    reg  [4*64-1:0] b_cpu_addr;
    reg  [4*64-1:0] b_cpu_wdata;
    reg  [3:0]      b_cpu_wen;
    reg  [4*2-1:0]  b_cpu_size;
    reg  [3:0]      b_cpu_port_io;
    wire [4*64-1:0] b_cpu_rdata;
    wire [3:0]      b_cpu_ready;
    wire [3:0]      b_cpu_accept;
    wire [4*2-1:0]  b_cpu_resp_code;

    wire        b_mem_req, b_mem_wen;
    wire [63:0] b_mem_addr, b_mem_wdata;
    wire [1:0]  b_mem_size;
    reg  [63:0] b_mem_rdata;
    reg         b_mem_ack;
    reg  [1:0]  b_mem_resp_code;

    wire        b_mmio_req, b_mmio_wen, b_mmio_port_io;
    wire [11:0] b_mmio_addr;
    wire [63:0] b_mmio_wdata;
    wire [1:0]  b_mmio_size;
    reg  [63:0] b_mmio_rdata;
    reg         b_mmio_ack;
    wire [3:0]  b_bus_err;

    mp64_bus #(
        .N_PORTS(4),
        .PORT_BITS(2)
    ) u_bus (
        .clk                  (clk),
        .rst_n                (rst_n),
        .cpu_valid            (b_cpu_valid),
        .cpu_addr             (b_cpu_addr),
        .cpu_wdata            (b_cpu_wdata),
        .cpu_wen              (b_cpu_wen),
        .cpu_size             (b_cpu_size),
        .cpu_port_io          (b_cpu_port_io),
        .cpu_requester_valid  (4'b0001),
        .cpu_requester_id     (32'd0),
        .cpu_rdata            (b_cpu_rdata),
        .cpu_ready            (b_cpu_ready),
        .cpu_accept           (b_cpu_accept),
        .cpu_resp_code        (b_cpu_resp_code),
        .mem_req              (b_mem_req),
        .mem_addr             (b_mem_addr),
        .mem_wdata            (b_mem_wdata),
        .mem_wen              (b_mem_wen),
        .mem_size             (b_mem_size),
        .mem_rdata            (b_mem_rdata),
        .mem_ack              (b_mem_ack),
        .mem_resp_code        (b_mem_resp_code),
        .mmio_req             (b_mmio_req),
        .mmio_addr            (b_mmio_addr),
        .mmio_wdata           (b_mmio_wdata),
        .mmio_wen             (b_mmio_wen),
        .mmio_size            (b_mmio_size),
        .mmio_port_io         (b_mmio_port_io),
        .mmio_requester_valid (),
        .mmio_requester_id    (),
        .mmio_rdata           (b_mmio_rdata),
        .mmio_ack             (b_mmio_ack),
        .qos_csr_wen          (1'b0),
        .qos_csr_addr         (8'd0),
        .qos_csr_wdata        (64'd0),
        .qos_csr_rdata        (),
        .bus_err              (b_bus_err)
    );

    integer accept_cnt, saw_mmio, saw_mem;
    always @(posedge clk) begin
        if (!rst_n) begin
            accept_cnt <= 0;
            saw_mmio   <= 0;
            saw_mem    <= 0;
        end else begin
            if (b_cpu_accept[0]) accept_cnt <= accept_cnt + 1;
            if (b_mmio_req)      saw_mmio   <= saw_mmio + 1;
            if (b_mem_req)       saw_mem    <= saw_mem + 1;
        end
    end

    // ========================================================================
    // PART B: Full mp64_soc integration DUT
    // ========================================================================
    reg  soc_rst_n;
    wire uart_txd;
    wire [7:0] debug_leds;

    mp64_soc #(
        .CLOCK_HZ          (100_000_000),
        .NUM_CORES         (1),
        .NUM_CLUSTERS      (1),
        .CORES_PER_CLUSTER (2),
        .MEM_DEPTH         (256)
    ) u_soc (
        .sys_clk        (clk),
        .sys_rst_n      (soc_rst_n),
        .uart_rxd       (1'b1),
        .uart_txd       (uart_txd),
        .phy_req        (),
        .phy_addr       (),
        .phy_wen        (),
        .phy_wdata      (),
        .phy_burst_len  (),
        .phy_cancel     (),
        .phy_rdata      (64'd0),
        .phy_rvalid     (1'b0),
        .phy_ready      (1'b1),
        .phy_error      (1'b0),
        .phy_cancel_done(1'b1),
        .sd_sck         (),
        .sd_mosi        (),
        .sd_miso        (1'b1),
        .sd_cs_n        (),
        .sd_card_present(1'b0),
        .sd_write_protected(1'b0),
        .sd1_sck        (),
        .sd1_mosi       (),
        .sd1_miso       (1'b1),
        .sd1_cs_n       (),
        .sd1_card_present(1'b0),
        .sd2_sck        (),
        .sd2_mosi       (),
        .sd2_miso       (1'b1),
        .sd2_cs_n       (),
        .sd2_card_present(1'b0),
        .sd3_sck        (),
        .sd3_mosi       (),
        .sd3_miso       (1'b1),
        .sd3_cs_n       (),
        .sd3_card_present(1'b0),
        .sd3_write_protected(1'b0),
        .nic_tx_valid   (),
        .nic_tx_data    (),
        .nic_tx_ready   (1'b0),
        .nic_rx_valid   (1'b0),
        .nic_rx_data    (8'd0),
        .nic_rx_ready   (),
        .nic_link_up    (1'b0),
        .cl_rq_valid    (1'b0),
        .cl_rq_ready    (),
        .cl_rq_addr     (64'd0),
        .cl_rq_wdata    (64'd0),
        .cl_rq_wen      (1'b0),
        .cl_rq_size     (2'd0),
        .cl_rq_len      (8'd0),
        .cl_rq_cancel   (1'b0),
        .cl_rs_valid    (),
        .cl_rs_ready    (1'b0),
        .cl_rs_rdata    (),
        .cl_rs_code     (),
        .cl_rs_last     (),
        .cl_dbt_valid   (),
        .cl_dbt_ready   (1'b0),
        .cl_dbt_src     (),
        .cl_dbr_valid   (1'b0),
        .cl_dbr_ready   (),
        .cl_dbr_dst     (8'd0),
        .cl_wq_valid    (),
        .cl_wq_ready    (1'b0),
        .cl_wq_addr     (),
        .cl_wq_data     (),
        .cl_wq_len      (),
        .cl_wq_zeros    (),
        .cl_wq_cancel   (),
        .cl_wa_valid    (1'b0),
        .cl_wa_ready    (),
        .cl_wa_code     (2'd0),
        .cl_sb_present  (1'b0),
        .cl_sb_rst_n    (),
        .cl_sb_stop_req (),
        .cl_sb_stopped  (1'b0),
        .cl_sb_ready    (1'b0),
        .cl_sb_id_req   (),
        .cl_sb_id_index (),
        .cl_sb_id_ack   (1'b0),
        .cl_sb_id_data  (64'd0),
        .cl_sb_boot_addr(),
        .cl_sb_boot_len (),
        .cl_sb_boot_arg (),
        .debug_leds     (debug_leds)
    );

    // Helper: write one byte into SoC Bank 0 SRAM (64-byte = 512-bit lines)
    task soc_write_byte(input integer addr, input [7:0] val);
        integer line, off;
    begin
        line = addr >> 6;
        off  = addr & 63;
        u_soc.u_memory.g_bank[0].u_sram.mem[line][off*8 +: 8] = val;
    end
    endtask

    task soc_write_qword(input integer addr, input [63:0] val);
        integer k;
    begin
        for (k = 0; k < 8; k = k + 1)
            soc_write_byte(addr + k, val[k*8 +: 8]);
    end
    endtask

    function [63:0] soc_read_qword(input integer addr);
        integer line, off;
    begin
        line = addr >> 6;
        off  = addr & 63;
        soc_read_qword = u_soc.u_memory.g_bank[0].u_sram.mem[line][off*8 +: 64];
    end
    endfunction

    // Helper emitter for small SoC program
    integer pc;
    task emit1(input [7:0] b0);
    begin
        soc_write_byte(pc, b0);
        pc = pc + 1;
    end
    endtask
    task emit2(input [7:0] b0, input [7:0] b1);
    begin
        emit1(b0); emit1(b1);
    end
    endtask
    task emit3(input [7:0] b0, input [7:0] b1, input [7:0] b2);
    begin
        emit1(b0); emit1(b1); emit1(b2);
    end
    endtask
    task emit_ldi64(input [3:0] rd, input [63:0] imm);
        integer k;
    begin
        emit1(8'hF0);
        emit1(8'h60);
        emit1({rd, 4'h0});
        for (k = 0; k < 8; k = k + 1)
            emit1(imm[k*8 +: 8]);
    end
    endtask
    task emit_ldi8(input [3:0] rd, input [7:0] imm);
    begin
        emit1(8'h60);
        emit1({rd, 4'h0});
        emit1(imm);
    end
    endtask

    integer cyc, i;
    integer uart_writes;
    reg [7:0] last_uart_byte;

    always @(posedge clk) begin
        if (!soc_rst_n) begin
            uart_writes    <= 0;
            last_uart_byte <= 8'd0;
        end else if (u_soc.mmio_sel_uart && u_soc.bus_mmio_wen &&
                     u_soc.mmio_addr_eff[3:0] == 4'h0 && u_soc.uart_ack) begin
            uart_writes    <= uart_writes + 1;
            last_uart_byte <= u_soc.bus_mmio_wdata[7:0];
        end
    end

    initial begin
        pass_count = 0;
        fail_count = 0;

        b_cpu_valid   = 4'd0;
        b_cpu_addr    = 256'd0;
        b_cpu_wdata   = 256'd0;
        b_cpu_wen     = 4'd0;
        b_cpu_size    = 8'd0;
        b_cpu_port_io = 4'd0;
        b_mem_rdata   = 64'd0;
        b_mem_ack     = 1'b0;
        b_mem_resp_code = BUS_RESP_OK;
        b_mmio_rdata  = 64'd0;
        b_mmio_ack    = 1'b0;

        rst_n     = 1'b0;
        soc_rst_n = 1'b0;
        repeat (4) @(posedge clk);
        rst_n = 1'b1;
        @(posedge clk);

        $display("=== Part A: mp64_bus single-arbitration snooped Port I/O ===");

        // --- A1: 64-bit snooped OUT (RAM -> MMIO) ---
        accept_cnt = 0;
        @(negedge clk);
        b_cpu_valid[0]        = 1'b1;
        b_cpu_port_io[0]      = 1'b1;
        b_cpu_wen[0]          = 1'b0;        // OUT: RAM read -> MMIO write
        b_cpu_addr[63:0]      = 64'h0000_0200;
        b_cpu_wdata[63:0]     = 64'd3;       // port 3
        b_cpu_size[1:0]       = BUS_DWORD;
        @(posedge clk); #1;
        check("A1 OUT leg1 asserts mem_req read DWORD",
              b_mem_req && !b_mem_wen && b_mem_size == BUS_DWORD &&
              b_mem_addr == 64'h0200 && !b_mmio_req);
        @(negedge clk);
        b_mem_rdata     = 64'hCAFE_BABE_1234_5678;
        b_mem_ack       = 1'b1;
        b_mem_resp_code = BUS_RESP_OK;
        @(posedge clk); #1;
        b_mem_ack = 1'b0;
        check("A1 OUT chains directly to MMIO write with snooped 64b data",
              !b_mem_req && b_mmio_req && b_mmio_wen && b_mmio_port_io &&
              b_mmio_size == BUS_DWORD && b_mmio_addr == 12'h600 &&
              b_mmio_wdata == 64'hCAFE_BABE_1234_5678 && !b_cpu_ready[0]);
        @(negedge clk);
        b_mmio_ack = 1'b1;
        @(posedge clk); #1;
        b_mmio_ack     = 1'b0;
        b_cpu_valid[0] = 1'b0;
        b_cpu_port_io[0] = 1'b0;
        check("A1 OUT completes with single cpu_accept and OK status",
              b_cpu_ready[0] && b_cpu_resp_code[1:0] == BUS_RESP_OK &&
              accept_cnt == 1);
        @(posedge clk);

        // --- A2: 64-bit snooped INP (MMIO -> RAM) ---
        accept_cnt = 0;
        @(negedge clk);
        b_cpu_valid[0]        = 1'b1;
        b_cpu_port_io[0]      = 1'b1;
        b_cpu_wen[0]          = 1'b1;        // INP: MMIO read -> RAM write
        b_cpu_addr[63:0]      = 64'h0000_0208;
        b_cpu_wdata[63:0]     = 64'd2;       // port 2
        b_cpu_size[1:0]       = BUS_DWORD;
        @(posedge clk); #1;
        check("A2 INP leg1 asserts mmio_req read DWORD",
              b_mmio_req && !b_mmio_wen && b_mmio_port_io &&
              b_mmio_size == BUS_DWORD && b_mmio_addr == 12'h400 && !b_mem_req);
        @(negedge clk);
        b_mmio_rdata = 64'h0123_4567_89AB_CDEF;
        b_mmio_ack   = 1'b1;
        @(posedge clk); #1;
        b_mmio_ack = 1'b0;
        check("A2 INP chains directly to RAM write with snooped 64b data",
              !b_mmio_req && b_mem_req && b_mem_wen &&
              b_mem_size == BUS_DWORD && b_mem_addr == 64'h0208 &&
              b_mem_wdata == 64'h0123_4567_89AB_CDEF && !b_cpu_ready[0]);
        @(negedge clk);
        b_mem_ack       = 1'b1;
        b_mem_resp_code = BUS_RESP_OK;
        @(posedge clk); #1;
        b_mem_ack      = 1'b0;
        b_cpu_valid[0] = 1'b0;
        b_cpu_port_io[0] = 1'b0;
        check("A2 INP completes with single cpu_accept and preserved cpu_rdata",
              b_cpu_ready[0] && b_cpu_resp_code[1:0] == BUS_RESP_OK &&
              b_cpu_rdata[63:0] == 64'h0123_4567_89AB_CDEF &&
              accept_cnt == 1);
        @(posedge clk);

        // --- A3: 8-bit OUT.B preserves snooped byte in cpu_rdata[7:0] ---
        @(negedge clk);
        b_cpu_valid[0]    = 1'b1;
        b_cpu_port_io[0]  = 1'b1;
        b_cpu_wen[0]      = 1'b0;
        b_cpu_addr[63:0]  = 64'h0000_0220;
        b_cpu_wdata[63:0] = 64'd1;
        b_cpu_size[1:0]   = BUS_BYTE;
        @(posedge clk);
        @(negedge clk);
        b_mem_rdata     = 64'h0000_0000_0000_005A;
        b_mem_ack       = 1'b1;
        b_mem_resp_code = BUS_RESP_OK;
        @(posedge clk); #1;
        b_mem_ack = 1'b0;
        @(negedge clk);
        b_mmio_rdata = 64'hFFFF_FFFF_FFFF_FFFF; // must not clobber cpu_rdata!
        b_mmio_ack   = 1'b1;
        @(posedge clk); #1;
        b_mmio_ack       = 1'b0;
        b_cpu_valid[0]   = 1'b0;
        b_cpu_port_io[0] = 1'b0;
        check("A3 OUT.B preserves snooped byte in cpu_rdata[7:0]",
              b_cpu_ready[0] && b_cpu_rdata[7:0] == 8'h5A);
        @(posedge clk);

        // --- A4: Atomic fault on OUT leg 1 aborts before MMIO ---
        saw_mmio = 0;
        @(negedge clk);
        b_cpu_valid[0]    = 1'b1;
        b_cpu_port_io[0]  = 1'b1;
        b_cpu_wen[0]      = 1'b0;
        b_cpu_addr[63:0]  = 64'h0000_0200;
        b_cpu_wdata[63:0] = 64'd3;
        b_cpu_size[1:0]   = BUS_DWORD;
        @(posedge clk);
        @(negedge clk);
        b_mem_ack       = 1'b1;
        b_mem_resp_code = BUS_RESP_TARGET_FAULT;
        @(posedge clk); #1;
        b_mem_ack        = 1'b0;
        b_cpu_valid[0]   = 1'b0;
        b_cpu_port_io[0] = 1'b0;
        check("A4 OUT RAM fault aborts atomically with zero MMIO write",
              b_cpu_ready[0] && b_bus_err[0] &&
              b_cpu_resp_code[1:0] == BUS_RESP_TARGET_FAULT &&
              !b_mmio_req && saw_mmio == 0);
        @(posedge clk);

        // --- A5: Atomic fault on INP leg 1 (MMIO timeout) aborts before RAM ---
        saw_mem = 0;
        @(negedge clk);
        b_cpu_valid[0]    = 1'b1;
        b_cpu_port_io[0]  = 1'b1;
        b_cpu_wen[0]      = 1'b1;
        b_cpu_addr[63:0]  = 64'h0000_0208;
        b_cpu_wdata[63:0] = 64'd5;
        b_cpu_size[1:0]   = BUS_DWORD;
        // Wait for MMIO watchdog timeout (64 cycles)
        cyc = 0;
        while (!b_cpu_ready[0] && cyc < 80) begin
            @(posedge clk); #1;
            cyc = cyc + 1;
        end
        b_cpu_valid[0]   = 1'b0;
        b_cpu_port_io[0] = 1'b0;
        check("A5 INP MMIO timeout aborts atomically with zero RAM write",
              b_cpu_ready[0] && b_bus_err[0] &&
              b_cpu_resp_code[1:0] == BUS_RESP_TARGET_FAULT &&
              !b_mem_req && saw_mem == 0);

        // ====================================================================
        // PART B: Full mp64_soc CPU + Bus + Port Bridge + NTT/UART/Fault
        // ====================================================================
        $display("=== Part B: Full mp64_soc 64-bit & 8-bit Port I/O integration ===");

        // Clear Bank 0 SRAM lines 0..15
        for (i = 0; i < 16; i = i + 1)
            u_soc.u_memory.g_bank[0].u_sram.mem[i] = 512'd0;

        // Data area at 0x0200:
        //   0x0200: 64'h0000_0000_0000_1234 (to OUT 2 -> NTT_Q @ 0x8C8)
        //   0x0208: 64'hDEAD_BEEF_CAFE_0000 (initial value at INP 2 dest)
        //   0x0220: byte 0x5A ('Z') for F7 91 (OUT.B 1 -> UART TX @ 0x000)
        soc_write_qword(16'h0200, 64'h0000_0000_0000_1234);
        soc_write_qword(16'h0208, 64'hDEAD_BEEF_CAFE_0000);
        soc_write_byte (16'h0220, 8'h5A);

        // IVT at 0x0100: slot 5 (IRQX_BUS = 5 -> offset 0x28) points to 0x0180
        soc_write_qword(16'h0128, 64'h0000_0000_0000_0180);

        // Trap handler at 0x0180: R8 <- CSR_IVEC_ID (0x24), then HALT
        pc = 16'h0180;
        emit2(8'hD0, 8'h24); // CSRR R0, 0x24
        emit2(8'h75, 8'h80); // MOV R8, R0
        emit1(8'h02);        // HALT

        // Main program at 0x0000:
        pc = 16'h0000;
        // Set SP (R15) = 0x0380, IVT = 0x0100
        emit_ldi64(4'hF, 64'h0000_0000_0000_0380);
        emit_ldi64(4'h0, 64'h0000_0000_0000_0100);
        emit2(8'hD8, 8'h04); // CSRW 0x04 (IVT_BASE), R0

        // Configure Port Bridge CSR at 0xFFFF_FF00_0000_0880:
        //   Port 1 (0x880, halfword) = 0x000 (UART TX)
        //   Port 2 (0x882, byte writes lo=0xC8, hi=0x08) = 0x8C8 (NTT_Q, 64b RW)
        //   BRIDGE_CTRL (0x88E, byte write) = 0x03 (ports 1 & 2 enabled, 3..7 off)
        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_0880);
        emit_ldi8(4'h1, 8'h00);
        emit2(8'h59, 8'hB1); // ST.H [R11], R1  (Port 1 = 0x000)

        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_0882);
        emit_ldi8(4'h1, 8'hC8);
        emit2(8'h57, 8'hB1); // ST.B [R11], R1  (Port 2 lo = 0xC8)
        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_0883);
        emit_ldi8(4'h1, 8'h08);
        emit2(8'h57, 8'hB1); // ST.B [R11], R1  (Port 2 hi = 0x08 -> 0x8C8)

        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_088E);
        emit_ldi8(4'h1, 8'h03);
        emit2(8'h57, 8'hB1); // ST.B [R11], R1  (BRIDGE_CTRL = 0x03)

        // Verify halfword readback of Port 2 (0x882) into R4
        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_0882);
        emit2(8'h58, 8'h4B); // LD.H R4, [R11]  -> 0x08C8
        // Verify byte readback of BRIDGE_CTRL (0x88E) into R5
        emit_ldi64(4'hB, 64'hFFFF_FF00_0000_088E);
        emit2(8'h56, 8'h5B); // LD.B R5, [R11]  -> 0x03

        // Test 64-bit OUT 2 popping Forth stack R14 (0x0200 -> 0x0208) into NTT_Q
        emit_ldi64(4'hE, 64'h0000_0000_0000_0200);
        emit1(8'hBE);        // SEX R14
        emit1(8'h92);        // OUT 2 (64-bit: NTT_Q <- M64[0x0200], R14 += 8)

        // Test 64-bit INP 2 reading NTT_Q back into M64[0x0208] (R14 stays 0x0208!)
        emit1(8'h9A);        // INP 2 (64-bit: M64[0x0208] <- NTT_Q, R14 unchanged)
        emit2(8'h75, 8'h6E); // MOV R6, R14 (snapshot R14 = 0x0208)

        // Test EXT.SKIP (F6 30 = SKIP.AL) over 1-byte OUT 2 (92) and 2-byte OUT.B 1 (F7 91)
        emit2(8'hF6, 8'h30); // SKIP.AL
        emit1(8'h92);        // skipped! (would advance R14 if executed)
        emit2(8'hF6, 8'h30); // SKIP.AL
        emit2(8'hF7, 8'h91); // skipped! (would send to UART and advance R14)

        // Test 8-bit OUT.B 1 (F7 91) sending 'Z' (0x5A) from R2=0x0220 to UART TX
        emit_ldi64(4'h2, 64'h0000_0000_0000_0220);
        emit1(8'hB2);        // SEX R2
        emit2(8'hF7, 8'h91); // OUT.B 1 (8-bit: UART <- 0x5A, R2 += 1, D <- 0x5A)
        emit2(8'h75, 8'h72); // MOV R7, R2 (snapshot R2 = 0x0221)

        // Test disabled port 5 (OUT 5 = 95) -> must trap IRQX_BUS without R2++!
        emit1(8'h95);        // OUT 5 (disabled -> bus fault -> IVT[5] -> R8=5, HALT)
        emit1(8'h02);        // HALT (unreachable if trap fires)

        // Release SoC reset and run until Core 0 halts
        repeat (2) @(posedge clk);
        soc_rst_n = 1'b1;

        cyc = 0;
        while (u_soc.g_core[0].u_cpu.cpu_state != 5'd7 && cyc < 5000) begin
            @(posedge clk);
            cyc = cyc + 1;
        end

        check("B1 SoC program reached HALT within budget",
              u_soc.g_core[0].u_cpu.cpu_state == 5'd7);
        check("B2 Port Bridge halfword readback (Port 2 = 0x08C8)",
              u_soc.g_core[0].u_cpu.R[4] == 64'h08C8);
        check("B3 Port Bridge byte readback (BRIDGE_CTRL = 0x03)",
              u_soc.g_core[0].u_cpu.R[5] == 64'h0003);
        check("B4 64-bit OUT 2 wrote 0x1234 to NTT_Q and popped R14 (+8)",
              u_soc.g_core[0].u_cpu.R[6] == 64'h0208 &&
              u_soc.u_ntt.q_reg == 32'h0000_1234);
        check("B5 64-bit INP 2 read 0x1234 into M64[0x0208] and kept R14",
              soc_read_qword(16'h0208) == 64'h0000_0000_0000_1234 &&
              u_soc.g_core[0].u_cpu.R[14] == 64'h0208);
        check("B6 EXT.SKIP skipped both 1-byte OUT and 2-byte OUT.B",
              u_soc.g_core[0].u_cpu.R[14] == 64'h0208 && uart_writes == 1);
        check("B7 8-bit F7 OUT.B 1 sent 'Z' (0x5A) to UART, R2+=1, D=0x5A",
              uart_writes == 1 && last_uart_byte == 8'h5A &&
              u_soc.g_core[0].u_cpu.R[7] == 64'h0221 &&
              u_soc.g_core[0].u_cpu.D == 8'h5A);
        check("B8 Disabled port OUT 5 trapped IRQX_BUS (5) without advancing R2",
              u_soc.g_core[0].u_cpu.R[8] == 64'd5 &&
              u_soc.g_core[0].u_cpu.R[2] == 64'h0221);

        $display("");
        $display("=== tb_port_io64: %0d passed, %0d failed ===",
                 pass_count, fail_count);
        if (fail_count != 0) $fatal(1, "tb_port_io64 failed");
        $finish;
    end

endmodule
