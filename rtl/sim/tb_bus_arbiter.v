// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_bus_arbiter.v — Testbench for mp64_bus
// ============================================================================
//
// Negedge-driven methodology:
//   - Drive inputs on @(negedge clk)
//   - Check outputs on @(posedge clk); #1
//
// Tests:
//   1. Reset clears all outputs
//   2. Single port memory read (request → ack with rdata)
//   3. Single port memory write
//   4. MMIO read (address in MMIO range)
//   5. Round-robin fairness (two ports requesting simultaneously)
//   6. QoS weight CSR write & read-back
//   7. Bandwidth throttling (port throttled after limit hit)
//   8. MMIO timeout and target-fault response
//   9. Memory timeout and recovery
//  10. Acknowledged target response wins the terminal watchdog edge
//  11. Epoch rollover precedes response accounting on the same edge
//

`timescale 1ns/1ps
`include "mp64_pkg.vh"

module tb_bus_arbiter;

    // ========================================================================
    // Parameters
    // ========================================================================
    localparam N_PORTS   = 4;
    localparam PORT_BITS = 3;
    localparam REQUESTER_ID_BITS = 8;
    localparam CLK_HALF  = 5;  // 100 MHz

    // ========================================================================
    // Signals
    // ========================================================================
    reg  clk, rst_n;

    reg  [N_PORTS-1:0]      cpu_valid;
    reg  [N_PORTS*64-1:0]   cpu_addr;
    reg  [N_PORTS*64-1:0]   cpu_wdata;
    reg  [N_PORTS-1:0]      cpu_wen;
    reg  [N_PORTS*2-1:0]    cpu_size;
    reg  [N_PORTS-1:0]      cpu_port_io;
    reg  [N_PORTS-1:0]      cpu_requester_valid;
    reg  [N_PORTS*REQUESTER_ID_BITS-1:0] cpu_requester_id;
    wire [N_PORTS*64-1:0]   cpu_rdata;
    wire [N_PORTS-1:0]      cpu_ready;
    wire [N_PORTS-1:0]      cpu_accept;
    wire [N_PORTS*2-1:0]    cpu_resp_code;
    wire [N_PORTS-1:0]      bus_err;

    wire        mem_req;
    wire [63:0] mem_addr;
    wire [63:0] mem_wdata;
    wire        mem_wen;
    wire [1:0]  mem_size;
    reg  [63:0] mem_rdata;
    reg         mem_ack;
    reg  [1:0]  mem_resp_code;

    wire        mmio_req;
    wire [11:0] mmio_addr;
    wire [63:0] mmio_wdata;
    wire        mmio_wen;
    wire [1:0]  mmio_size;
    wire        mmio_requester_valid;
    wire [REQUESTER_ID_BITS-1:0] mmio_requester_id;
    reg  [63:0] mmio_rdata;
    reg         mmio_ack;

    reg         qos_csr_wen;
    reg  [7:0]  qos_csr_addr;
    reg  [63:0] qos_csr_wdata;
    wire [63:0] qos_csr_rdata;

    // ========================================================================
    // Assertions
    // ========================================================================
    integer pass_count;
    integer fail_count;
    integer test_num;

    task check;
        input [255:0] label;
        input         cond;
        begin
            test_num = test_num + 1;
            if (cond) begin
                pass_count = pass_count + 1;
                $display("  [PASS %0d] %0s", test_num, label);
            end else begin
                fail_count = fail_count + 1;
                $display("  [FAIL %0d] %0s", test_num, label);
            end
        end
    endtask

    // ========================================================================
    // Clock
    // ========================================================================
    initial clk = 0;
    always #CLK_HALF clk = ~clk;

    // ========================================================================
    // DUT
    // ========================================================================
    mp64_bus #(
        .N_PORTS   (N_PORTS),
        .PORT_BITS (PORT_BITS),
        .REQUESTER_ID_BITS(REQUESTER_ID_BITS)
    ) dut (
        .clk           (clk),
        .rst_n         (rst_n),
        .cpu_valid     (cpu_valid),
        .cpu_addr      (cpu_addr),
        .cpu_wdata     (cpu_wdata),
        .cpu_wen       (cpu_wen),
        .cpu_size      (cpu_size),
        .cpu_port_io   (cpu_port_io),
        .cpu_requester_valid(cpu_requester_valid),
        .cpu_requester_id(cpu_requester_id),
        .cpu_rdata     (cpu_rdata),
        .cpu_ready     (cpu_ready),
        .cpu_accept    (cpu_accept),
        .cpu_resp_code (cpu_resp_code),
        .mem_req       (mem_req),
        .mem_addr      (mem_addr),
        .mem_wdata     (mem_wdata),
        .mem_wen       (mem_wen),
        .mem_size      (mem_size),
        .mem_rdata     (mem_rdata),
        .mem_ack       (mem_ack),
        .mem_resp_code (mem_resp_code),
        .mmio_req      (mmio_req),
        .mmio_addr     (mmio_addr),
        .mmio_wdata    (mmio_wdata),
        .mmio_wen      (mmio_wen),
        .mmio_size     (mmio_size),
        .mmio_requester_valid(mmio_requester_valid),
        .mmio_requester_id(mmio_requester_id),
        .mmio_rdata    (mmio_rdata),
        .mmio_ack      (mmio_ack),
        .qos_csr_wen   (qos_csr_wen),
        .qos_csr_addr  (qos_csr_addr),
        .qos_csr_wdata (qos_csr_wdata),
        .qos_csr_rdata (qos_csr_rdata),
        .bus_err       (bus_err)
    );

    // ========================================================================
    // Helper tasks
    // ========================================================================

    task reset;
        begin
            rst_n         <= 1'b0;
            cpu_valid     <= {N_PORTS{1'b0}};
            cpu_addr      <= {(N_PORTS*64){1'b0}};
            cpu_wdata     <= {(N_PORTS*64){1'b0}};
            cpu_wen       <= {N_PORTS{1'b0}};
            cpu_size      <= {(N_PORTS*2){1'b0}};
            cpu_port_io   <= {N_PORTS{1'b0}};
            cpu_requester_valid <= {N_PORTS{1'b0}};
            cpu_requester_id <=
                {(N_PORTS*REQUESTER_ID_BITS){1'b0}};
            mem_rdata     <= 64'd0;
            mem_ack       <= 1'b0;
            mem_resp_code <= BUS_RESP_OK;
            mmio_rdata    <= 64'd0;
            mmio_ack      <= 1'b0;
            qos_csr_wen   <= 1'b0;
            qos_csr_addr  <= 8'd0;
            qos_csr_wdata <= 64'd0;
            @(negedge clk);
            @(negedge clk);
            @(negedge clk);
            rst_n <= 1'b1;
            @(negedge clk);
        end
    endtask

    // Drive a request on port `p`
    task drive_req;
        input [PORT_BITS-1:0] p;
        input [63:0]          addr;
        input [63:0]          wdata;
        input                 wen;
        input [1:0]           sz;
        begin
            cpu_valid[p]       <= 1'b1;
            cpu_addr[p*64 +: 64]  <= addr;
            cpu_wdata[p*64 +: 64] <= wdata;
            cpu_wen[p]         <= wen;
            cpu_size[p*2 +: 2] <= sz;
            cpu_requester_valid[p] <= 1'b1;
            cpu_requester_id[
                p*REQUESTER_ID_BITS +: REQUESTER_ID_BITS] <= p;
        end
    endtask

    // Clear a port's request
    task clear_req;
        input [PORT_BITS-1:0] p;
        begin
            cpu_valid[p]       <= 1'b0;
            cpu_wen[p]         <= 1'b0;
        end
    endtask

    // Wait for mem_req, supply rdata, ack
    task mem_respond;
        input [63:0] rdata;
        integer watchdog;
        begin
            watchdog = 0;
            while (!mem_req && watchdog < 50) begin
                @(negedge clk);
                watchdog = watchdog + 1;
            end
            @(negedge clk);
            mem_rdata <= rdata;
            mem_ack   <= 1'b1;
            @(negedge clk);
            mem_ack   <= 1'b0;
        end
    endtask

    // Wait for mmio_req, supply rdata, ack
    task mmio_respond;
        input [63:0] rdata;
        integer watchdog;
        begin
            watchdog = 0;
            while (!mmio_req && watchdog < 50) begin
                @(negedge clk);
                watchdog = watchdog + 1;
            end
            @(negedge clk);
            mmio_rdata <= rdata;
            mmio_ack   <= 1'b1;
            @(negedge clk);
            mmio_ack   <= 1'b0;
        end
    endtask

    // Wait for cpu_ready on port p
    task wait_ready;
        input [PORT_BITS-1:0] p;
        integer watchdog;
        begin
            watchdog = 0;
            while (!cpu_ready[p] && watchdog < 100) begin
                @(posedge clk); #1;
                watchdog = watchdog + 1;
            end
        end
    endtask

    // ========================================================================
    // Main test sequence
    // ========================================================================
    initial begin
        $dumpfile("tb_bus_arbiter.vcd");
        $dumpvars(0, tb_bus_arbiter);

        pass_count = 0;
        fail_count = 0;
        test_num   = 0;

        $display("=== tb_bus_arbiter ===");

        // ---- Test 1: Reset ----
        $display("--- Test 1: Reset ---");
        reset;
        @(posedge clk); #1;
        check("mem_req clear after reset",  mem_req  == 1'b0);
        check("mmio_req clear after reset", mmio_req == 1'b0);
        check("requester valid clear after reset",
              mmio_requester_valid == 1'b0);
        check("cpu_ready clear after reset",cpu_ready == {N_PORTS{1'b0}});
        check("cpu_accept clear without a request",
              cpu_accept == {N_PORTS{1'b0}});
        check("response code clear without READY",
              cpu_resp_code == {(N_PORTS*2){1'b0}});

        // ---- Test 2: Single port memory read ----
        $display("--- Test 2: Memory read port 0 ---");
        @(negedge clk);
        drive_req(0, 64'h0000_0100, 64'd0, 1'b0, 2'd3);  // read addr 0x100, dword
        #1;
        check("capture-edge ACCEPT is one-hot for port 0",
              cpu_accept == 4'b0001);

        // Wait for arbiter to issue mem_req
        begin : blk_t2
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("mem_req asserted for read", mem_req == 1'b1);
        check("ACCEPT drops after the capture edge",
              cpu_accept == {N_PORTS{1'b0}});
        check("mem_addr correct",         mem_addr == 64'h0000_0100);
        check("mem_wen is 0 for read",    mem_wen  == 1'b0);

        // Respond from memory
        @(negedge clk);
        mem_rdata <= 64'hDEAD_BEEF_CAFE_BABE;
        mem_ack   <= 1'b1;
        @(negedge clk);
        mem_ack   <= 1'b0;

        // Wait for cpu_ready
        wait_ready(0);
        check("cpu_ready[0] asserted",    cpu_ready[0] == 1'b1);
        check("cpu_rdata correct",        cpu_rdata[0*64 +: 64] == 64'hDEAD_BEEF_CAFE_BABE);
        check("memory success reports OK",
              cpu_resp_code[0*2 +: 2] == BUS_RESP_OK);

        @(negedge clk);
        clear_req(0);
        @(negedge clk);

        // ---- Test 3: Single port memory write ----
        $display("--- Test 3: Memory write port 1 ---");
        @(negedge clk);
        drive_req(1, 64'h0000_0200, 64'h1234_5678_9ABC_DEF0, 1'b1, 2'd3);

        begin : blk_t3
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("mem_req for write",    mem_req    == 1'b1);
        check("mem_addr for write",   mem_addr   == 64'h0000_0200);
        check("mem_wen is 1",         mem_wen    == 1'b1);
        check("mem_wdata correct",    mem_wdata  == 64'h1234_5678_9ABC_DEF0);

        @(negedge clk);
        mem_ack <= 1'b1;
        @(negedge clk);
        mem_ack <= 1'b0;

        wait_ready(1);
        check("cpu_ready[1] for write", cpu_ready[1] == 1'b1);

        @(negedge clk);
        clear_req(1);
        @(negedge clk);

        // ---- Test 4: MMIO read ----
        $display("--- Test 4: MMIO read ---");
        @(negedge clk);
        // MMIO address: upper 32 bits = 0xFFFF_FF00, lower 12 bits = UART
        drive_req(0, 64'hFFFF_FF00_0000_0000, 64'd0, 1'b0, 2'd3);
        cpu_requester_id[0 +: REQUESTER_ID_BITS] <= 8'd13;

        begin : blk_t4
            integer wd;
            wd = 0;
            while (!mmio_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("mmio_req asserted",       mmio_req  == 1'b1);
        check("mmio_addr is UART",       mmio_addr == 12'h000);
        check("mmio_wen is 0 for read",  mmio_wen  == 1'b0);
        check("mmio requester is valid", mmio_requester_valid == 1'b1);
        check("mmio requester ID captured", mmio_requester_id == 8'd13);

        // Source-side metadata may change once the arbiter has captured the
        // request. The peripheral-facing identity must remain stable until
        // the delayed response completes.
        @(negedge clk);
        cpu_requester_valid[0] <= 1'b0;
        cpu_requester_id[0 +: REQUESTER_ID_BITS] <= 8'd55;
        repeat (3) @(posedge clk); #1;
        check("delayed requester valid remains captured",
              mmio_requester_valid == 1'b1);
        check("delayed requester ID remains captured",
              mmio_requester_id == 8'd13);

        @(negedge clk);
        mmio_rdata <= 64'h0000_0000_0000_0055;  // UART RX = 'U'
        mmio_ack   <= 1'b1;
        @(negedge clk);
        mmio_ack   <= 1'b0;

        wait_ready(0);
        check("mmio rdata correct", cpu_rdata[0*64 +: 64] == 64'h0000_0000_0000_0055);
        check("requester valid clears after response",
              mmio_requester_valid == 1'b0);

        @(negedge clk);
        clear_req(0);
        @(negedge clk);

        // A DMA/internal-style request retains an explicit invalid bit even
        // though the physical port still has an arbitrary ID bus value.
        drive_req(3, 64'hFFFF_FF00_0000_0600, 64'd0, 1'b0, 2'd0);
        cpu_requester_valid[3] <= 1'b0;
        cpu_requester_id[
            3*REQUESTER_ID_BITS +: REQUESTER_ID_BITS] <= 8'hA5;
        begin : blk_t4_invalid
            integer wd;
            wd = 0;
            while (!mmio_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("invalid requester transaction reaches MMIO", mmio_req == 1'b1);
        check("invalid requester bit remains clear",
              mmio_requester_valid == 1'b0);
        check("invalid requester ID bus is captured exactly",
              mmio_requester_id == 8'hA5);
        @(negedge clk);
        mmio_rdata <= 64'd1;
        mmio_ack <= 1'b1;
        @(negedge clk);
        mmio_ack <= 1'b0;
        wait_ready(3);
        @(negedge clk);
        clear_req(3);
        @(negedge clk);

        // ---- Test 5: Round-robin (two ports) ----
        $display("--- Test 5: Round-robin fairness ---");
        @(negedge clk);
        // Both port 0 and port 1 request simultaneously
        drive_req(0, 64'h0000_0300, 64'd0, 1'b0, 2'd3);
        drive_req(1, 64'h0000_0400, 64'd0, 1'b0, 2'd3);

        // First grant should go to port 0 (or 1, depending on last_grant)
        begin : blk_t5a
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("first mem_req in RR", mem_req == 1'b1);

        // Remember which port was served first
        begin : blk_t5b
            reg first_was_0;
            first_was_0 = (mem_addr == 64'h0000_0300);
            check("one port served first", mem_addr == 64'h0000_0300 ||
                                           mem_addr == 64'h0000_0400);
            // Ack first
            @(negedge clk);
            mem_rdata <= 64'hAAAA;
            mem_ack   <= 1'b1;
            @(negedge clk);
            mem_ack   <= 1'b0;

            // Wait for the served port's ready
            if (first_was_0) begin
                wait_ready(0);
                @(negedge clk);
                clear_req(0);
            end else begin
                wait_ready(1);
                @(negedge clk);
                clear_req(1);
            end

            // Second port should now be served
            begin : blk_t5c
                integer wd2;
                wd2 = 0;
                while (!mem_req && wd2 < 20) begin
                    @(posedge clk); #1;
                    wd2 = wd2 + 1;
                end
            end

            if (first_was_0)
                check("second port served", mem_addr == 64'h0000_0400);
            else
                check("second port served", mem_addr == 64'h0000_0300);

            @(negedge clk);
            mem_rdata <= 64'hBBBB;
            mem_ack   <= 1'b1;
            @(negedge clk);
            mem_ack   <= 1'b0;

            if (first_was_0) begin
                wait_ready(1);
                @(negedge clk);
                clear_req(1);
            end else begin
                wait_ready(0);
                @(negedge clk);
                clear_req(0);
            end
        end
        @(negedge clk);

        // ---- Test 6: QoS weight CSR write & read-back ----
        $display("--- Test 6: QoS CSR ---");
        @(negedge clk);
        qos_csr_wen   <= 1'b1;
        qos_csr_addr  <= 8'h58;  // CSR_QOS_WEIGHT
        qos_csr_wdata <= 64'h04030201;  // port0=1, port1=2, port2=3, port3=4
        @(negedge clk);
        qos_csr_wen   <= 1'b0;
        @(posedge clk); #1;
        // Read back (CSR read is registered, need one more cycle)
        @(posedge clk); #1;
        check("QoS weight readback [7:0]",   qos_csr_rdata[7:0]   == 8'd1);
        check("QoS weight readback [15:8]",  qos_csr_rdata[15:8]  == 8'd2);
        check("QoS weight readback [23:16]", qos_csr_rdata[23:16] == 8'd3);
        check("QoS weight readback [31:24]", qos_csr_rdata[31:24] == 8'd4);

        // ---- Test 7: BW limit throttling ----
        $display("--- Test 7: BW throttling ---");
        // Set port 2 BW limit to 1 (only 1 transaction per epoch)
        @(negedge clk);
        qos_csr_wen   <= 1'b1;
        qos_csr_addr  <= 8'h59;  // CSR_QOS_BWLIMIT
        qos_csr_wdata <= 64'h0000_0001_0000_0000;  // port2 limit=1, others=0
        @(negedge clk);
        qos_csr_wen   <= 1'b0;
        @(negedge clk);

        // First transaction for port 2 — should work
        drive_req(2, 64'h0000_0500, 64'd0, 1'b0, 2'd3);
        begin : blk_t7a
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("port 2 first req passes", mem_req == 1'b1);
        @(negedge clk);
        mem_rdata <= 64'hCCCC;
        mem_ack   <= 1'b1;
        @(negedge clk);
        mem_ack   <= 1'b0;
        wait_ready(2);
        @(negedge clk);
        clear_req(2);
        @(negedge clk);

        // Second transaction for port 2 — should be throttled
        // Also issue port 3 request to verify port 3 is not throttled
        drive_req(2, 64'h0000_0600, 64'd0, 1'b0, 2'd3);
        drive_req(3, 64'h0000_0700, 64'd0, 1'b0, 2'd3);
        begin : blk_t7b
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        // Should serve port 3 since port 2 is throttled
        check("throttled port skipped", mem_addr == 64'h0000_0700);
        @(negedge clk);
        mem_rdata <= 64'hDDDD;
        mem_ack   <= 1'b1;
        @(negedge clk);
        mem_ack   <= 1'b0;
        wait_ready(3);
        @(negedge clk);
        clear_req(2);
        clear_req(3);
        @(negedge clk);

        // ---- Test 8: MMIO timeout (no ack → sentinel + bus_err) ----
        $display("--- Test 8: MMIO timeout ---");
        reset;
        @(negedge clk);
        drive_req(0, 64'hFFFF_FF00_0000_0100, 64'd0, 1'b0, 2'd3);

        // Wait for mmio_req to assert
        begin : blk_t8a
            integer wd;
            wd = 0;
            while (!mmio_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T8 mmio_req asserted", mmio_req == 1'b1);

        // Do NOT assert mmio_ack — let it timeout
        // Wait for cpu_ready (should fire after 63 cycles)
        begin : blk_t8b
            integer wd;
            wd = 0;
            while (!cpu_ready[0] && wd < 200) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T8 cpu_ready after timeout",   cpu_ready[0] == 1'b1);
        check("T8 sentinel rdata",            cpu_rdata[0*64 +: 64] == 64'hDEAD_DEAD_DEAD_DEAD);
        check("T8 bus_err[0] asserted",       bus_err[0] == 1'b1);
        check("T8 MMIO timeout reports target fault",
              cpu_resp_code[0*2 +: 2] == BUS_RESP_TARGET_FAULT);
        // Verify sticky latch via CSR read
        @(negedge clk);
        qos_csr_addr <= 8'h5A;  // CSR_BUS_ERR
        @(posedge clk); #1;
        @(posedge clk); #1;
        check("T8 sticky bit set",            qos_csr_rdata[0] == 1'b1);
        // Write-1-to-clear the sticky bit
        @(negedge clk);
        qos_csr_wen   <= 1'b1;
        qos_csr_addr  <= 8'h5A;
        qos_csr_wdata <= 64'h0000_0000_0000_0001;
        @(negedge clk);
        qos_csr_wen   <= 1'b0;
        @(posedge clk); #1;
        @(posedge clk); #1;
        check("T8 sticky cleared by W1C",     qos_csr_rdata[0] == 1'b0);

        @(negedge clk);
        clear_req(0);
        @(negedge clk);

        // ---- Test 9: MEM timeout (no ack → sentinel + bus_err) ----
        $display("--- Test 9: MEM timeout ---");
        reset;
        @(negedge clk);
        drive_req(1, 64'h0000_0800, 64'd0, 1'b0, 2'd3);

        // Wait for mem_req to assert
        begin : blk_t9a
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T9 mem_req asserted", mem_req == 1'b1);

        // Do NOT assert mem_ack — let it timeout
        // Wait for cpu_ready (should fire after 255 cycles)
        begin : blk_t9b
            integer wd;
            wd = 0;
            while (!cpu_ready[1] && wd < 500) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T9 cpu_ready after timeout",   cpu_ready[1] == 1'b1);
        check("T9 sentinel rdata",            cpu_rdata[1*64 +: 64] == 64'hDEAD_DEAD_DEAD_DEAD);
        check("T9 bus_err[1] asserted",       bus_err[1] == 1'b1);
        check("T9 memory watchdog reports memory timeout",
              cpu_resp_code[1*2 +: 2] == BUS_RESP_MEM_TIMEOUT);
        // Verify bus returns to IDLE (can serve another request)
        @(negedge clk);
        clear_req(1);
        @(negedge clk);
        drive_req(2, 64'h0000_0900, 64'd0, 1'b0, 2'd3);
        begin : blk_t9c
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T9 bus recovers for new req",  mem_req == 1'b1);
        @(negedge clk);
        mem_rdata <= 64'hBEEF;
        mem_ack   <= 1'b1;
        @(negedge clk);
        mem_ack   <= 1'b0;
        wait_ready(2);
        check("T9 recovery data correct",     cpu_rdata[2*64 +: 64] == 64'hBEEF);
        @(negedge clk);
        clear_req(2);
        @(negedge clk);

        // ---- Test 10: target-classified terminal response ----------------
        $display("--- Test 10: MEM target fault response ---");
        reset;
        @(negedge clk);
        drive_req(0, 64'h0000_0A00, 64'd0, 1'b0, 2'd0);
        #1;
        check("T10 ACCEPT identifies the captured requester",
              cpu_accept == 4'b0001);

        begin : blk_t10a
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T10 mem_req asserted", mem_req == 1'b1);

        @(negedge clk);
        // A target response on the watchdog's terminal cycle wins over the
        // arbiter-generated MEM_TIMEOUT classification.  Put the same edge
        // on the 65536-cycle epoch boundary: rollover happens first, then the
        // acknowledged target response is counted in the new epoch.
        force dut.mem_timeout = 8'hff;
        force dut.epoch_timer = 16'hffff;
        mem_rdata     <= 64'd0;
        mem_resp_code <= BUS_RESP_TARGET_FAULT;
        mem_ack       <= 1'b1;
        @(negedge clk);
        release dut.mem_timeout;
        release dut.epoch_timer;
        mem_ack       <= 1'b0;
        mem_resp_code <= BUS_RESP_OK;
        wait_ready(0);
        check("T10 target response completes requester", cpu_ready[0]);
        check("T10 preserves target-fault classification",
              cpu_resp_code[0*2 +: 2] == BUS_RESP_TARGET_FAULT);
        check("T10 target fault raises architectural bus error", bus_err[0]);
        check("T10 boundary target response starts new epoch count at one",
              dut.qos_bw_cnt[0] == 16'd1);
        @(negedge clk);
        clear_req(0);
        @(negedge clk);

        // ---- Test 11: epoch boundary with watchdog timeout ----------------
        $display("--- Test 11: BW epoch/timeout collision ---");
        reset;
        @(negedge clk);
        drive_req(1, 64'h0000_0B00, 64'd0, 1'b0, 2'd0);
        begin : blk_t11a
            integer wd;
            wd = 0;
            while (!mem_req && wd < 20) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("T11 mem_req asserted", mem_req == 1'b1);

        @(negedge clk);
        dut.qos_bw_cnt[0] = 16'd5;
        dut.qos_bw_cnt[1] = 16'd7;
        force dut.epoch_timer = 16'hffff;
        force dut.mem_timeout = 8'hff;
        // No mem_ack: this is an arbiter-generated timeout, not a counted
        // target response, so the fresh epoch remains empty.
        @(negedge clk);
        release dut.epoch_timer;
        release dut.mem_timeout;
        wait_ready(1);
        check("T11 boundary watchdog produces memory timeout",
              cpu_ready[1] &&
              cpu_resp_code[1*2 +: 2] == BUS_RESP_MEM_TIMEOUT);
        check("T11 boundary watchdog leaves all fresh-epoch counts at zero",
              dut.qos_bw_cnt[0] == 16'd0 &&
              dut.qos_bw_cnt[1] == 16'd0);
        @(negedge clk);
        clear_req(1);
        @(negedge clk);

        // ================================================================
        // Summary
        // ================================================================
        $display("");
        $display("=== tb_bus_arbiter: %0d passed, %0d failed ===",
                 pass_count, fail_count);
        if (fail_count > 0)
            $fatal(1, "tb_bus_arbiter failed %0d checks", fail_count);

        #100;
        $finish;
    end

    // Timeout watchdog
    initial begin
        #200000;
        $fatal(1, "tb_bus_arbiter timeout");
    end

endmodule
