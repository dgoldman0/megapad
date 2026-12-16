// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// tb_memory.v — Testbench for mp64_memory
// ============================================================================
//
// Negedge-driven methodology.
//
// Tests:
//   1.  Reset clears acks
//   2.  CPU dword write + read-back (Bank 0)
//   3.  CPU byte write + read-back (sub-word RMW)
//   4.  CPU half write + read-back
//   5.  CPU word write + read-back
//   6.  Tile 512-bit write + read-back (Bank 0)
//   7.  HBW bank 1 CPU write + read
//   8.  HBW bank 2 tile write + read
//   9.  Held CPU requests execute once (internal RMW and external forward)
//  10.  Concurrent tile + CPU on different banks
//  11.  Invalid tile requests accept and return a precise terminal error
//  12.  CPU accesses outside the memory map fault without traffic: above the
//       map, past a bank's rows, and between the video window and the HBW
//       banks; the video window is still forwarded
//

`timescale 1ns/1ps

module tb_memory;

    // ========================================================================
    // Parameters
    // ========================================================================
    localparam CLK_HALF   = 5;

    // Use small banks for simulation speed
    localparam BANK_DEPTH = 64;
    localparam ADDR_W_T   = 6;   // log2(64)
    localparam ADDR_W_C   = 9;   // log2(64*8)

    // ========================================================================
    // Signals
    // ========================================================================
    reg          clk, rst_n;

    reg          cpu_req;
    reg  [63:0]  cpu_addr;
    reg  [63:0]  cpu_wdata;
    reg          cpu_wen;
    reg  [1:0]   cpu_size;
    wire [63:0]  cpu_rdata;
    wire         cpu_ack;
    wire         cpu_fault;

    reg          tile_req;
    reg  [31:0]  tile_addr;
    reg          tile_wen;
    reg  [511:0] tile_wdata;
    wire         tile_accept;
    wire [511:0] tile_rdata;
    wire         tile_ack;
    wire         tile_error;
    wire [63:0]  tile_fault_addr;

    wire         ext_req;
    wire [63:0]  ext_addr;
    wire [63:0]  ext_wdata;
    wire         ext_wen;
    wire [1:0]   ext_size;
    reg  [63:0]  ext_rdata;
    reg          ext_ack;

    // ========================================================================
    // Assertions
    // ========================================================================
    integer pass_count, fail_count, test_num;
    integer bank0_ce_count, tile_ce_count, tile_accept_count;
    integer ext_req_rise_count;
    reg     ext_req_d;

    task check;
        input [511:0] label;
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

    // Count physical target transactions, not just CPU acknowledgements.  A
    // held request must not start another SRAM operation or external request
    // while the registered ACK is making its way back through the bus.
    always @(posedge clk) begin
        if (!rst_n) begin
            bank0_ce_count   = 0;
            tile_ce_count    = 0;
            tile_accept_count = 0;
            ext_req_rise_count = 0;
            ext_req_d        <= 1'b0;
        end else begin
            if (dut.bank_b_ce[0])
                bank0_ce_count = bank0_ce_count + 1;
            if (|dut.bank_a_ce)
                tile_ce_count = tile_ce_count + 1;
            if (tile_accept)
                tile_accept_count = tile_accept_count + 1;
            if (ext_req && !ext_req_d)
                ext_req_rise_count = ext_req_rise_count + 1;
            ext_req_d <= ext_req;
        end
    end

    // ========================================================================
    // DUT
    // ========================================================================
    mp64_memory #(
        .BANK_DEPTH  (BANK_DEPTH),
        .ADDR_W_TILE (ADDR_W_T),
        .ADDR_W_CPU  (ADDR_W_C)
    ) dut (
        .clk       (clk),
        .rst_n     (rst_n),
        .cpu_req   (cpu_req),
        .cpu_addr  (cpu_addr),
        .cpu_wdata (cpu_wdata),
        .cpu_wen   (cpu_wen),
        .cpu_size  (cpu_size),
        .cpu_rdata (cpu_rdata),
        .cpu_ack   (cpu_ack),
        .cpu_fault (cpu_fault),
        .tile_req  (tile_req),
        .tile_addr (tile_addr),
        .tile_wen  (tile_wen),
        .tile_wdata(tile_wdata),
        .tile_accept(tile_accept),
        .tile_rdata(tile_rdata),
        .tile_ack  (tile_ack),
        .tile_error(tile_error),
        .tile_fault_addr(tile_fault_addr),
        .ext_req   (ext_req),
        .ext_addr  (ext_addr),
        .ext_wdata (ext_wdata),
        .ext_wen   (ext_wen),
        .ext_size  (ext_size),
        .ext_rdata (ext_rdata),
        .ext_ack   (ext_ack)
    );

    // ========================================================================
    // Helper tasks
    // ========================================================================

    task reset;
        begin
            rst_n      <= 1'b0;
            cpu_req    <= 1'b0;
            cpu_addr   <= 64'd0;
            cpu_wdata  <= 64'd0;
            cpu_wen    <= 1'b0;
            cpu_size   <= 2'd0;
            tile_req   <= 1'b0;
            tile_addr  <= 32'd0;
            tile_wen   <= 1'b0;
            tile_wdata <= 512'd0;
            ext_rdata  <= 64'd0;
            ext_ack    <= 1'b0;
            @(negedge clk);
            @(negedge clk);
            @(negedge clk);
            rst_n <= 1'b1;
            @(negedge clk);
        end
    endtask

    // CPU request (holds until ack)
    task cpu_write;
        input [63:0] addr;
        input [63:0] wdata;
        input [1:0]  sz;
        integer wd;
        begin
            @(negedge clk);
            cpu_req   <= 1'b1;
            cpu_addr  <= addr;
            cpu_wdata <= wdata;
            cpu_wen   <= 1'b1;
            cpu_size  <= sz;
            wd = 0;
            while (!cpu_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            @(negedge clk);
            cpu_req <= 1'b0;
            cpu_wen <= 1'b0;
        end
    endtask

    task cpu_read;
        input [63:0] addr;
        input [1:0]  sz;
        output [63:0] rdata;
        integer wd;
        begin
            @(negedge clk);
            cpu_req   <= 1'b1;
            cpu_addr  <= addr;
            cpu_wdata <= 64'd0;
            cpu_wen   <= 1'b0;
            cpu_size  <= sz;
            wd = 0;
            while (!cpu_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            rdata = cpu_rdata;
            @(negedge clk);
            cpu_req <= 1'b0;
        end
    endtask

    // An access outside the memory map: one ACK with CPU_FAULT, read data
    // zero, no SRAM enable and no external request, however long REQ stays
    // high.
    task unmapped_access;
        input [63:0]  addr;
        input         wen;
        input [255:0] label;
        integer wd;
        integer faults;
        integer ce_before;
        integer rises_before;
        begin
            ce_before    = bank0_ce_count;
            rises_before = ext_req_rise_count;
            faults       = 0;
            @(negedge clk);
            cpu_req   <= 1'b1;
            cpu_addr  <= addr;
            cpu_wdata <= 64'hDEAD_0000_0000_0001;
            cpu_wen   <= wen;
            cpu_size  <= SZ_DWORD;
            wd = 0;
            while (!cpu_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            check({label, ": ACK carries the fault"},
                  cpu_ack && cpu_fault && cpu_rdata == 64'd0);
            repeat (6) begin
                if (cpu_fault) faults = faults + 1;
                @(posedge clk); #1;
            end
            check({label, ": one fault while REQ is held"}, faults == 1);
            check({label, ": no SRAM or external traffic"},
                  bank0_ce_count == ce_before &&
                  ext_req_rise_count == rises_before && !ext_req);
            @(negedge clk);
            cpu_req <= 1'b0;
            cpu_wen <= 1'b0;
            @(negedge clk);
        end
    endtask

    task tile_write;
        input [31:0]  addr;
        input [511:0] wdata;
        integer wd;
        begin
            @(negedge clk);
            tile_req   <= 1'b1;
            tile_addr  <= addr;
            tile_wdata <= wdata;
            tile_wen   <= 1'b1;
            wd = 0;
            while (!tile_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            @(negedge clk);
            tile_req <= 1'b0;
            tile_wen <= 1'b0;
        end
    endtask

    task tile_read;
        input [31:0]   addr;
        output [511:0] rdata;
        integer wd;
        begin
            @(negedge clk);
            tile_req  <= 1'b1;
            tile_addr <= addr;
            tile_wen  <= 1'b0;
            wd = 0;
            while (!tile_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            rdata = tile_rdata;
            @(negedge clk);
            tile_req <= 1'b0;
        end
    endtask

    // ========================================================================
    // Bus size constants
    // ========================================================================
    localparam [1:0] SZ_BYTE  = 2'd0;
    localparam [1:0] SZ_HALF  = 2'd1;
    localparam [1:0] SZ_WORD  = 2'd2;
    localparam [1:0] SZ_DWORD = 2'd3;

    // ========================================================================
    // Main test sequence
    // ========================================================================
    reg [63:0]  rd64;
    reg [511:0] rd512;

    initial begin
        $dumpfile("tb_memory.vcd");
        $dumpvars(0, tb_memory);

        pass_count = 0;
        fail_count = 0;
        test_num   = 0;

        $display("=== tb_memory ===");

        // ---- Test 1: Reset ----
        $display("--- Test 1: Reset ---");
        reset;
        @(posedge clk); #1;
        check("cpu_ack clear after reset",  cpu_ack  == 1'b0);
        check("tile_accept clear after reset", tile_accept == 1'b0);
        check("tile_ack clear after reset", tile_ack == 1'b0);
        check("tile_error clear after reset", tile_error == 1'b0);
        check("ext_req clear after reset",  ext_req  == 1'b0);

        // ---- Test 2: CPU dword write + read (Bank 0) ----
        $display("--- Test 2: CPU dword write+read ---");
        // Write 64 bits at address 0x40 (row 1, word 0 in tiny bank)
        cpu_write(64'h0000_0000_0000_0040, 64'hAAAA_BBBB_CCCC_DDDD, SZ_DWORD);
        cpu_read(64'h0000_0000_0000_0040, SZ_DWORD, rd64);
        check("dword readback", rd64 == 64'hAAAA_BBBB_CCCC_DDDD);

        // ---- Test 3: CPU byte write + read ----
        $display("--- Test 3: CPU byte RMW ---");
        // First write a known dword, then overwrite one byte
        cpu_write(64'h0000_0000_0000_0080, 64'h0102_0304_0506_0708, SZ_DWORD);
        // Overwrite byte at offset 2 (addr 0x82) with 0xFF
        cpu_write(64'h0000_0000_0000_0082, 64'h00FF, SZ_BYTE);
        cpu_read(64'h0000_0000_0000_0080, SZ_DWORD, rd64);
        check("byte RMW correct", rd64 == 64'h0102_0304_05FF_0708);

        // ---- Test 4: CPU half write ----
        $display("--- Test 4: CPU half RMW ---");
        cpu_write(64'h0000_0000_0000_00C0, 64'hFFFF_FFFF_FFFF_FFFF, SZ_DWORD);
        // Overwrite halfword at offset 4 (addr 0xC4)
        cpu_write(64'h0000_0000_0000_00C4, 64'h1234, SZ_HALF);
        cpu_read(64'h0000_0000_0000_00C0, SZ_DWORD, rd64);
        check("half RMW correct", rd64 == 64'hFFFF_1234_FFFF_FFFF);

        // ---- Test 5: CPU word write ----
        $display("--- Test 5: CPU word RMW ---");
        cpu_write(64'h0000_0000_0000_0100, 64'h0000_0000_0000_0000, SZ_DWORD);
        // Overwrite upper 32 bits (offset 4)
        cpu_write(64'h0000_0000_0000_0104, 64'hDEAD_BEEF, SZ_WORD);
        cpu_read(64'h0000_0000_0000_0100, SZ_DWORD, rd64);
        check("word RMW correct", rd64 == 64'hDEAD_BEEF_0000_0000);

        // Keep REQ asserted well beyond ACK, matching the registered bus
        // master's release timing.  The byte update must remain exactly one
        // SRAM read plus one SRAM write.
        $display("--- Test 5b: Held internal request is one-shot ---");
        cpu_write(64'h0000_0000_0000_0180,
                  64'h1122_3344_5566_7788, SZ_DWORD);
        begin : blk_t5b
            integer ce_before;
            integer wd;
            ce_before = bank0_ce_count;
            @(negedge clk);
            cpu_req   <= 1'b1;
            cpu_addr  <= 64'h0000_0000_0000_0183;
            cpu_wdata <= 64'h0000_0000_0000_00AA;
            cpu_wen   <= 1'b1;
            cpu_size  <= SZ_BYTE;
            wd = 0;
            while (!cpu_ack && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            repeat (4) begin
                @(posedge clk); #1;
            end
            check("held byte request performs one physical RMW",
                  (bank0_ce_count - ce_before) == 2);
            @(negedge clk);
            cpu_req <= 1'b0;
            cpu_wen <= 1'b0;
            @(negedge clk);
        end
        cpu_read(64'h0000_0000_0000_0180, SZ_DWORD, rd64);
        check("held byte request updates exactly one lane",
              rd64 == 64'h1122_3344_AA66_7788);

        // ---- Test 6: Tile 512-bit write + read (Bank 0) ----
        $display("--- Test 6: Tile write+read ---");
        begin : blk_t6
            reg [511:0] pattern;
            integer i;
            pattern = 512'd0;
            for (i = 0; i < 8; i = i + 1)
                pattern[i*64 +: 64] = {32'd0, i[31:0]} + 64'hA000;
            tile_write(32'h0000_0000, pattern);
            tile_read(32'h0000_0000, rd512);
            check("tile 512b readback", rd512 == pattern);
        end

        // ---- Test 7: HBW Bank 1 ----
        $display("--- Test 7: HBW Bank 1 ---");
        // Bank 1 base: 0xFFD0_0000
        cpu_write(64'h0000_0000_FFD0_0000, 64'hBEEF_FACE, SZ_DWORD);
        cpu_read(64'h0000_0000_FFD0_0000, SZ_DWORD, rd64);
        check("HBW bank 1 readback", rd64 == 64'hBEEF_FACE);

        // ---- Test 8: HBW Bank 2 tile ----
        $display("--- Test 8: HBW Bank 2 tile ---");
        tile_write(32'hFFE0_0040, {8{64'hCAFE_0000_0000_0001}});
        tile_read(32'hFFE0_0040, rd512);
        check("HBW bank 2 tile readback", rd512 == {8{64'hCAFE_0000_0000_0001}});

        // ---- Test 8b: Invalid tile address returns a terminal error ----
        $display("--- Test 8b: Invalid tile target completion ---");
        begin : blk_t8b
            integer ce_before;
            integer accepts_before;
            ce_before      = tile_ce_count;
            accepts_before = tile_accept_count;
            @(negedge clk);
            tile_req   <= 1'b1;
            tile_addr  <= 32'h8000_003F;
            tile_wdata <= {8{64'hBAD0_BAD0_BAD0_BAD0}};
            tile_wen   <= 1'b1;
            @(posedge clk); #1;
            check("invalid tile request is explicitly accepted",
                  tile_accept && !tile_ack);
            @(posedge clk); #1;
            check("invalid tile request receives registered ACK", tile_ack);
            check("invalid tile request reports target error", tile_error);
            check("invalid tile fault address is the 64-byte beat base",
                  tile_fault_addr == 64'h0000_0000_8000_0000);
            check("invalid tile write never enables SRAM",
                  tile_ce_count == ce_before);

            // Keeping REQ high across and beyond ACK must not re-accept it.
            repeat (4) begin
                @(posedge clk); #1;
            end
            check("held invalid tile request is accepted exactly once",
                  tile_accept_count == accepts_before + 1);
            check("invalid tile response is a one-cycle pulse",
                  !tile_ack && !tile_error);
            @(negedge clk);
            tile_req <= 1'b0;
            tile_wen <= 1'b0;
            @(negedge clk);
        end

        // ---- Test 9: External forward ----
        $display("--- Test 9: External forward ---");
        @(negedge clk);
        cpu_req   <= 1'b1;
        cpu_addr  <= 64'h0000_0000_8000_0000;  // outside all banks
        cpu_wdata <= 64'd0;
        cpu_wen   <= 1'b0;
        cpu_size  <= SZ_DWORD;

        begin : blk_t9
            integer wd;
            wd = 0;
            while (!ext_req && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        check("ext_req asserted", ext_req == 1'b1);
        check("ext_addr correct", ext_addr == 64'h0000_0000_8000_0000);

        // Drive ext response and wait for FSM to process it
        @(negedge clk);
        ext_rdata <= 64'hE00E_0A10;
        ext_ack   <= 1'b1;
        // Posedge: FSM processes ext_ack → cpu_ack<=1, cpu_state<=IDLE
        @(posedge clk); #1;
        check("ext rdata returned", cpu_rdata == 64'hE00E_0A10);
        // Leave cpu_req held after ACK: the memory boundary must suppress a
        // second external pulse until it observes REQ low.
        @(negedge clk);
        ext_ack <= 1'b0;
        repeat (4) begin
            @(posedge clk); #1;
        end
        check("held external request produces one target transaction",
              ext_req_rise_count == 1);
        @(negedge clk);
        cpu_req <= 1'b0;
        @(negedge clk);

        // Once REQ has dropped, a new external request must be accepted.
        @(negedge clk);
        cpu_req  <= 1'b1;
        cpu_addr <= 64'h0000_0000_8000_0008;
        begin : blk_t9_recovery
            integer wd;
            wd = 0;
            while (!ext_req && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
        end
        @(posedge clk); #1;
        check("new external request is accepted after held REQ drops",
              ext_req && (ext_req_rise_count == 2));
        @(negedge clk);
        ext_rdata <= 64'hA55A_5AA5_1234_5678;
        ext_ack   <= 1'b1;
        @(posedge clk); #1;
        @(negedge clk);
        ext_ack <= 1'b0;
        cpu_req <= 1'b0;
        @(negedge clk);

        // ---- Test 10: Concurrent tile + CPU different banks ----
        $display("--- Test 10: Concurrent access ---");
        // Write to bank 0 via CPU, bank 1 via tile concurrently
        @(negedge clk);
        cpu_req    <= 1'b1;
        cpu_addr   <= 64'h0000_0000_0000_0140;
        cpu_wdata  <= 64'hC00C_0000;
        cpu_wen    <= 1'b1;
        cpu_size   <= SZ_DWORD;
        tile_req   <= 1'b1;
        tile_addr  <= 32'hFFD0_0080;
        tile_wdata <= {8{64'h1111_C0CC}};
        tile_wen   <= 1'b1;

        begin : blk_t10
            integer wd;
            reg cpu_done, tile_done;
            cpu_done  = 0;
            tile_done = 0;
            wd = 0;
            while ((!cpu_done || !tile_done) && wd < 50) begin
                @(posedge clk); #1;
                if (cpu_ack) cpu_done = 1;
                if (tile_ack) tile_done = 1;
                wd = wd + 1;
            end
            check("concurrent CPU ack",  cpu_done  == 1);
            check("concurrent tile ack", tile_done == 1);
        end
        @(negedge clk);
        cpu_req  <= 1'b0;
        cpu_wen  <= 1'b0;
        tile_req <= 1'b0;
        tile_wen <= 1'b0;
        @(negedge clk);

        // Verify both writes stuck
        cpu_read(64'h0000_0000_0000_0140, SZ_DWORD, rd64);
        check("concurrent CPU data", rd64 == 64'hC00C_0000);

        tile_read(32'hFFD0_0080, rd512);
        check("concurrent tile data", rd512 == {8{64'h1111_C0CC}});

        // ---- Test 12: Accesses outside the memory map ----
        $display("--- Test 12: Outside the memory map ---");
        unmapped_access(64'h4000_0000_0010_0000, 1'b1,
                        "above the map");
        // BANK_DEPTH 64 gives 4 KiB banks: the rest of the 1 MiB slot is
        // no memory, where the old decode aliased bank rows.
        unmapped_access(64'h0000_0000_0000_1000, 1'b1,
                        "past Bank 0's rows");
        unmapped_access(64'h0000_0000_FFD0_2000, 1'b0,
                        "past an HBW bank's rows");
        unmapped_access(64'h0000_0000_FF40_0000, 1'b0,
                        "between video and HBW");
        // The old decode wrapped 0x1000 onto Bank 0's first word.
        cpu_read(64'h0000_0000_0000_0000, SZ_DWORD, rd64);
        check("Bank 0's first word is untouched by the faulted write",
              rd64 == 64'h0000_0000_0000_A000);

        // The video window is forwarded to the external controller.
        begin : blk_t12_vram
            integer wd;
            integer rises_before;
            rises_before = ext_req_rise_count;
            @(negedge clk);
            cpu_req  <= 1'b1;
            cpu_addr <= 64'h0000_0000_FF00_0040;
            cpu_wen  <= 1'b0;
            cpu_size <= SZ_DWORD;
            wd = 0;
            while (!ext_req && wd < 50) begin
                @(posedge clk); #1;
                wd = wd + 1;
            end
            check("video window access is forwarded",
                  ext_req && ext_addr == 64'h0000_0000_FF00_0040);
            @(negedge clk);
            ext_rdata <= 64'h0000_0000_5EE0_0001;
            ext_ack   <= 1'b1;
            @(posedge clk); #1;
            check("forwarded video read answers without a fault",
                  cpu_ack && !cpu_fault &&
                  cpu_rdata == 64'h0000_0000_5EE0_0001);
            @(negedge clk);
            ext_ack <= 1'b0;
            cpu_req <= 1'b0;
            @(negedge clk);
            check("video window access makes one external request",
                  ext_req_rise_count == rises_before + 1);
        end

        // The tile port answers past a bank's rows with an error.
        begin : blk_t12_tile
            integer ce_before;
            ce_before = tile_ce_count;
            @(negedge clk);
            tile_req   <= 1'b1;
            tile_addr  <= 32'h0000_1000;
            tile_wdata <= {8{64'hBAD1_BAD1_BAD1_BAD1}};
            tile_wen   <= 1'b1;
            @(posedge clk); #1;
            @(posedge clk); #1;
            check("tile access past Bank 0's rows reports an error",
                  tile_ack && tile_error &&
                  tile_fault_addr == 64'h0000_0000_0000_1000);
            check("faulted tile write never enables SRAM",
                  tile_ce_count == ce_before);
            @(negedge clk);
            tile_req <= 1'b0;
            tile_wen <= 1'b0;
            @(negedge clk);
        end
        tile_read(32'h0000_0000, rd512);
        check("Bank 0 row 0 keeps its pattern after the faulted tile write",
              rd512[63:0] == 64'h0000_0000_0000_A000);

        // ================================================================
        // Summary
        // ================================================================
        $display("");
        $display("=== tb_memory: %0d passed, %0d failed ===",
                 pass_count, fail_count);
        if (fail_count > 0)
            $fatal(1, "*** FAILURES DETECTED ***");

        #100;
        $finish;
    end

    // Timeout
    initial begin
        #500000;
        $display("TIMEOUT");
        $finish;
    end

endmodule
