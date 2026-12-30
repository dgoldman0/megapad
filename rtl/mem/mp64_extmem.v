// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_extmem.v — External Memory Controller (Portable, 64-Byte Burst)
// ============================================================================
//
// Arbitrates CPU/chiplet 64-bit accesses (1..8 word bursts) and tile 512-bit
// accesses (8-word 64-byte bursts) onto a decoupled generic PHY.
//
// PHY burst protocol (1..8 consecutive 64-bit words per command):
//
//   Single-beat (PHY_BURST_LEN == 1):
//     1. PHY_REQ and its payload remain stable until PHY_READY accepts them.
//     2. PHY_REQ drops after launch.
//     3. PHY_ACK later terminates that word; PHY_ERROR qualifies the response.
//
//   Read burst (PHY_WEN == 0, PHY_BURST_LEN == N in 2..8):
//     1. One PHY_REQ && PHY_READY launch presents the base word address and N.
//     2. PHY_REQ drops after launch.
//     3. The PHY emits N PHY_ACK beats in ascending word order (base + k*8).
//        PHY_ERROR on beat k terminates upstream with exact fault address
//        base + k*8; if k < N-1, PHY_CANCEL is held until PHY_CANCEL_DONE.
//
//   Write burst (PHY_WEN == 1, PHY_BURST_LEN == N in 2..8):
//     1. Beat 0 launches at base with PHY_BURST_LEN == N and word 0.
//     2. Beats 1..N-1 stream on consecutive PHY_REQ && PHY_READY edges with
//        advancing PHY_ADDR (base + k*8) and PHY_WDATA (word k).
//     3. After beat N-1 is accepted, PHY_REQ drops and the PHY emits N PHY_ACK
//        beats in ascending word order (or early PHY_ERROR + flush).
//
// A tile access issues one 8-word (64-byte) PHY burst.  The controller retains
// the 512-bit write payload and read staging internally after TILE_ACCEPT, so
// the shared tile arbiter can release its payload slot.  The CPU/arbiter port
// shares the same 512-bit write staging register when CPU_BURST_LEN is 2..8
// (aligned dword bursts, up to 64 bytes) and emits one CPU_ACK per completed
// beat with CPU_LAST on the final beat (or error).  Subword CPU writes remain
// single-beat read-modify-write transactions.
//
// Both launch and response phases are bounded to 255 cycles per physical beat.
// A response timeout (or mid-burst fault/abort) retires upstream at the
// deadline, then holds PHY_CANCEL until PHY_CANCEL_DONE guarantees that no
// response from the abandoned PHY epoch can arrive.  Reset uses the same flush
// barrier.
//
// Coding standard: Verilog-2001, sync reset, non-blocking assigns.
//

module mp64_extmem (
    input  wire         clk,
    input  wire         rst_n,

    // === CPU / arbiter port (1..8 beat 64-bit, up to 64-byte bursts) ===
    input  wire         cpu_req,
    input  wire [31:0]  cpu_addr,
    input  wire [63:0]  cpu_wdata,
    input  wire         cpu_wen,
    input  wire [1:0]   cpu_size,
    input  wire [3:0]   cpu_burst_len,   // 0 or 1 = single beat; 2..8 = dword burst
    input  wire [511:0] cpu_burst_wdata, // write payload when cpu_wen && burst > 1
    output reg  [63:0]  cpu_rdata,
    output reg          cpu_ack,
    output reg          cpu_last,
    // Pulses with CPU_ACK (and CPU_LAST) when the access failed: launch or
    // response timed out, or the PHY answered with an error.  CPU_RDATA is 0.
    output reg          cpu_error,

    // === Tile port (8 physical words, 512-bit = 64-byte burst) ===
    input  wire         tile_req,
    input  wire [31:0]  tile_addr,
    input  wire [511:0] tile_wdata,
    input  wire         tile_wen,
    input  wire         tile_cancel,
    output reg          tile_accept,
    output reg  [511:0] tile_rdata,
    output reg          tile_ack,
    output reg          tile_error,
    output reg  [63:0]  tile_fault_addr,
    // One pulse per successfully acknowledged physical word in the active
    // tile transaction.  This sits below the 512-bit terminal boundary so a
    // faulted transfer's acknowledged prefix remains exactly accountable.
    output reg          tile_word_done,

    // === Generic PHY interface ===
    output wire         phy_req,
    output reg  [31:0]  phy_addr,
    output reg  [63:0]  phy_wdata,
    output reg          phy_wen,
    input  wire         phy_ready,
    input  wire [63:0]  phy_rdata,
    input  wire         phy_ack,
    input  wire         phy_error,
    output reg          phy_cancel,
    input  wire         phy_cancel_done,
    output reg  [3:0]   phy_burst_len
);

    `include "mp64_pkg.vh"

    // ========================================================================
    // FSM and retained transaction state
    // ========================================================================
    localparam [2:0] EXT_IDLE        = 3'd0;
    localparam [2:0] EXT_CPU_LAUNCH  = 3'd1;
    localparam [2:0] EXT_CPU_WAIT    = 3'd2;
    localparam [2:0] EXT_TILE_LAUNCH = 3'd3;
    localparam [2:0] EXT_TILE_WAIT   = 3'd4;
    localparam [2:0] EXT_PHY_FLUSH   = 3'd5;

    reg [2:0]   state;
    // Counts cycles already spent in the current beat's launch or response
    // phase.  With zero loaded on entry, old value 254 is the 255th cycle.
    reg [7:0]   word_timer;
    reg         phy_launch_pending;

    // Shared burst beat tracking and 512-bit write staging (CPU and tile
    // transactions never overlap in this controller).
    reg [2:0]   launch_idx;
    reg [2:0]   ack_idx;
    reg [2:0]   burst_last_r;
    reg [31:0]  burst_addr_r;
    reg         burst_wen_r;
    reg [511:0] burst_wdata_r;

    reg         cpu_req_seen;
    reg         cpu_cancelled;
    reg [31:0]  cpu_addr_r;
    reg [63:0]  cpu_wdata_r;
    reg [1:0]   cpu_size_r;
    reg         cpu_rmw;
    reg         cpu_rmw_write;

    reg         tile_req_seen;
    reg         tile_cancelled;

    // Normalize CPU burst length: aligned 64-bit dword bursts of 2..8 words,
    // otherwise single-beat (1).
    wire [3:0] cpu_eff_len =
        (cpu_size == BUS_DWORD && cpu_burst_len >= 4'd2)
            ? ((cpu_burst_len > 4'd8) ? 4'd8 : cpu_burst_len)
            : 4'd1;
    wire [3:0] cpu_eff_last = cpu_eff_len - 4'd1;

    function [63:0] merge_subword;
        input [63:0] old_word;
        input [63:0] new_data;
        input [1:0]  access_size;
        input [2:0]  address_lane;
        reg [63:0] merged;
        begin
            merged = old_word;
            case (access_size)
                BUS_BYTE: merged[address_lane*8 +: 8] = new_data[7:0];
                BUS_HALF: merged[address_lane[2:1]*16 +: 16] =
                          new_data[15:0];
                BUS_WORD: merged[address_lane[2]*32 +: 32] =
                          new_data[31:0];
                default:  merged = new_data;
            endcase
            merge_subword = merged;
        end
    endfunction

    function [63:0] burst_word;
        input [511:0] image;
        input [2:0]   word_index;
        begin
            burst_word = image[word_index*64 +: 64];
        end
    endfunction

    // A stale terminal ACK is not allowed to overlap a new beat-0 launch.
    // Once beat 0 of a write burst has launched (launch_idx != 0), later
    // beats stream consecutively without re-gating on PHY_ACK.
    assign phy_req = phy_launch_pending &&
                     ((launch_idx != 3'd0) || !phy_ack);

    // ========================================================================
    // Main FSM
    // ========================================================================
    always @(posedge clk) begin
        if (!rst_n) begin
            // Synchronous reset invalidates any response epoch that may have
            // launched on or before this edge.  Do not reopen the upstream
            // boundary until the PHY explicitly completes the flush.
            state              <= EXT_PHY_FLUSH;
            word_timer         <= 8'd0;
            phy_launch_pending <= 1'b0;
            launch_idx         <= 3'd0;
            ack_idx            <= 3'd0;
            burst_last_r       <= 3'd0;
            burst_addr_r       <= 32'd0;
            burst_wen_r        <= 1'b0;
            burst_wdata_r      <= 512'd0;
            cpu_req_seen       <= 1'b0;
            cpu_cancelled      <= 1'b0;
            cpu_addr_r         <= 32'd0;
            cpu_wdata_r        <= 64'd0;
            cpu_size_r         <= BUS_DWORD;
            cpu_rmw            <= 1'b0;
            cpu_rmw_write      <= 1'b0;
            tile_req_seen      <= 1'b0;
            tile_cancelled     <= 1'b0;
            cpu_rdata          <= 64'd0;
            cpu_ack            <= 1'b0;
            cpu_last           <= 1'b0;
            cpu_error          <= 1'b0;
            tile_accept        <= 1'b0;
            tile_rdata         <= 512'd0;
            tile_ack           <= 1'b0;
            tile_error         <= 1'b0;
            tile_fault_addr    <= 64'd0;
            tile_word_done     <= 1'b0;
            phy_addr           <= 32'd0;
            phy_wdata          <= 64'd0;
            phy_wen            <= 1'b0;
            phy_cancel         <= 1'b1;
            phy_burst_len      <= 4'd0;
        end else begin
            cpu_ack         <= 1'b0;
            cpu_last        <= 1'b0;
            cpu_error       <= 1'b0;
            tile_accept     <= 1'b0;
            tile_ack        <= 1'b0;
            tile_error      <= 1'b0;
            tile_fault_addr <= 64'd0;
            tile_word_done  <= 1'b0;

            // A held upstream request is accepted only once.  Tile payloads
            // may be released immediately after the explicit accept pulse.
            if (!cpu_req)
                cpu_req_seen <= 1'b0;
            if (!tile_req)
                tile_req_seen <= 1'b0;

            case (state)
                // ============================================================
                // IDLE — capture one complete upstream payload; tile priority
                // ============================================================
                EXT_IDLE: begin
                    phy_launch_pending <= 1'b0;
                    phy_cancel         <= 1'b0;
                    launch_idx         <= 3'd0;
                    ack_idx            <= 3'd0;

                    if (tile_req && !tile_req_seen) begin
                        tile_req_seen      <= 1'b1;
                        tile_accept        <= 1'b1;
                        tile_cancelled     <= tile_cancel;
                        burst_last_r       <= 3'd7;
                        burst_wen_r        <= tile_wen;
                        burst_addr_r       <= tile_addr;
                        burst_wdata_r      <= tile_wdata;
                        phy_addr           <= tile_addr;
                        phy_wdata          <= tile_wdata[63:0];
                        phy_wen            <= tile_wen;
                        phy_burst_len      <= 4'd8;
                        phy_launch_pending <= 1'b1;
                        word_timer         <= 8'd0;
                        state              <= EXT_TILE_LAUNCH;
                    end else if (cpu_req && !cpu_req_seen) begin
                        cpu_req_seen  <= 1'b1;
                        cpu_cancelled <= 1'b0;
                        cpu_addr_r    <= cpu_addr;
                        cpu_wdata_r   <= cpu_wdata;
                        cpu_size_r    <= cpu_size;
                        cpu_rmw       <= cpu_wen && (cpu_size != BUS_DWORD);
                        cpu_rmw_write <= 1'b0;
                        burst_last_r  <= cpu_eff_last[2:0];
                        burst_wen_r   <= cpu_wen;
                        burst_addr_r  <= {cpu_addr[31:3], 3'b000};
                        burst_wdata_r <= cpu_burst_wdata;
                        phy_addr      <= {cpu_addr[31:3], 3'b000};
                        phy_burst_len <= cpu_eff_len;
                        if (cpu_wen && (cpu_size != BUS_DWORD)) begin
                            phy_wen   <= 1'b0;
                            phy_wdata <= 64'd0;
                        end else if (cpu_wen && (cpu_eff_len >= 4'd2)) begin
                            phy_wen   <= 1'b1;
                            phy_wdata <= cpu_burst_wdata[63:0];
                        end else begin
                            phy_wen   <= cpu_wen;
                            phy_wdata <= cpu_wdata;
                        end
                        phy_launch_pending <= 1'b1;
                        word_timer         <= 8'd0;
                        state              <= EXT_CPU_LAUNCH;
                    end
                end

                // ============================================================
                // CPU_LAUNCH — launch single beat, read burst, or write beats
                // ============================================================
                EXT_CPU_LAUNCH: begin
                    if (phy_req && phy_ready) begin
                        word_timer <= 8'd0;
                        if (!cpu_req) begin
                            // Withdrawn on the cycle this beat launched.
                            phy_launch_pending <= 1'b0;
                            cpu_cancelled      <= 1'b1;
                            if (burst_wen_r && (launch_idx != burst_last_r)) begin
                                // Abort partial write burst cleanly at PHY.
                                phy_cancel <= 1'b1;
                                state      <= EXT_PHY_FLUSH;
                            end else begin
                                state <= EXT_CPU_WAIT;
                            end
                        end else if (burst_wen_r && !cpu_rmw &&
                                     (launch_idx != burst_last_r)) begin
                            // Stream next write beat on the following cycle.
                            launch_idx <= launch_idx + 3'd1;
                            phy_addr   <= burst_addr_r +
                                {26'd0, launch_idx + 3'd1, 3'b000};
                            phy_wdata  <= burst_word(
                                burst_wdata_r, launch_idx + 3'd1);
                        end else begin
                            // Single beat, read burst command, or final write
                            // beat launched: proceed to response phase.
                            phy_launch_pending <= 1'b0;
                            state              <= EXT_CPU_WAIT;
                        end
                    end else if (!cpu_req) begin
                        phy_launch_pending <= 1'b0;
                        cpu_cancelled      <= 1'b1;
                        if (launch_idx == 3'd0) begin
                            state <= EXT_IDLE;
                        end else begin
                            // Earlier beats already entered the PHY.
                            phy_cancel <= 1'b1;
                            state      <= EXT_PHY_FLUSH;
                        end
                    end else if (word_timer == 8'd254) begin
                        phy_launch_pending <= 1'b0;
                        cpu_rdata          <= 64'd0;
                        cpu_ack            <= 1'b1;
                        cpu_last           <= 1'b1;
                        cpu_error          <= 1'b1;
                        if (launch_idx == 3'd0) begin
                            state <= EXT_IDLE;
                        end else begin
                            phy_cancel <= 1'b1;
                            state      <= EXT_PHY_FLUSH;
                        end
                    end else begin
                        word_timer <= word_timer + 8'd1;
                    end
                end

                // ============================================================
                // CPU_WAIT — collect 1..8 beat responses or timeout
                // ============================================================
                EXT_CPU_WAIT: begin
                    if (!cpu_req)
                        cpu_cancelled <= 1'b1;

                    if (phy_ack) begin
                        word_timer <= 8'd0;
                        if (cpu_cancelled || !cpu_req) begin
                            // Drain withdrawn request without emitting ACK.
                            if (phy_error && (ack_idx != burst_last_r)) begin
                                phy_cancel <= 1'b1;
                                state      <= EXT_PHY_FLUSH;
                            end else if (ack_idx == burst_last_r) begin
                                state <= EXT_IDLE;
                            end else begin
                                ack_idx <= ack_idx + 3'd1;
                            end
                        end else if (phy_error) begin
                            cpu_rdata <= 64'd0;
                            cpu_ack   <= 1'b1;
                            cpu_last  <= 1'b1;
                            cpu_error <= 1'b1;
                            if (ack_idx == burst_last_r) begin
                                state <= EXT_IDLE;
                            end else begin
                                phy_cancel <= 1'b1;
                                state      <= EXT_PHY_FLUSH;
                            end
                        end else if (cpu_rmw && !cpu_rmw_write) begin
                            // Subword read finished; launch full-word write
                            // once PHY_ACK returns low.
                            phy_wen            <= 1'b1;
                            phy_wdata          <= merge_subword(
                                phy_rdata, cpu_wdata_r, cpu_size_r,
                                cpu_addr_r[2:0]);
                            cpu_rmw_write      <= 1'b1;
                            launch_idx         <= 3'd0;
                            ack_idx            <= 3'd0;
                            phy_launch_pending <= 1'b1;
                            state              <= EXT_CPU_LAUNCH;
                        end else begin
                            cpu_rdata <= burst_wen_r ? 64'd0 : phy_rdata;
                            cpu_ack   <= 1'b1;
                            cpu_last  <= (ack_idx == burst_last_r);
                            if (ack_idx == burst_last_r) begin
                                state <= EXT_IDLE;
                            end else begin
                                ack_idx <= ack_idx + 3'd1;
                            end
                        end
                    end else if (word_timer == 8'd254) begin
                        phy_launch_pending <= 1'b0;
                        if (!(cpu_cancelled || !cpu_req)) begin
                            cpu_rdata <= 64'd0;
                            cpu_ack   <= 1'b1;
                            cpu_last  <= 1'b1;
                            cpu_error <= 1'b1;
                        end
                        phy_cancel <= 1'b1;
                        state      <= EXT_PHY_FLUSH;
                    end else begin
                        word_timer <= word_timer + 8'd1;
                    end
                end

                // ============================================================
                // TILE_LAUNCH — single 64-byte burst (1 cmd read, 8 beat write)
                // ============================================================
                EXT_TILE_LAUNCH: begin
                    if (phy_req && phy_ready) begin
                        // READY on the 255th launch cycle wins.  Cancellation
                        // sampled with that launch is retained for drain/flush.
                        word_timer <= 8'd0;
                        if (tile_cancel)
                            tile_cancelled <= 1'b1;

                        if (burst_wen_r && (launch_idx != burst_last_r)) begin
                            if (tile_cancelled || tile_cancel) begin
                                // Abort partial write burst cleanly at PHY.
                                phy_launch_pending <= 1'b0;
                                tile_ack           <= 1'b1;
                                phy_cancel         <= 1'b1;
                                state              <= EXT_PHY_FLUSH;
                            end else begin
                                launch_idx <= launch_idx + 3'd1;
                                phy_addr   <= burst_addr_r +
                                    {26'd0, launch_idx + 3'd1, 3'b000};
                                phy_wdata  <= burst_word(
                                    burst_wdata_r, launch_idx + 3'd1);
                            end
                        end else begin
                            // Read burst command or final write beat launched.
                            phy_launch_pending <= 1'b0;
                            state              <= EXT_TILE_WAIT;
                        end
                    end else if (tile_cancelled || tile_cancel) begin
                        tile_cancelled     <= 1'b1;
                        phy_launch_pending <= 1'b0;
                        tile_ack           <= 1'b1;
                        if (launch_idx == 3'd0) begin
                            state <= EXT_IDLE;
                        end else begin
                            phy_cancel <= 1'b1;
                            state      <= EXT_PHY_FLUSH;
                        end
                    end else if (word_timer == 8'd254) begin
                        phy_launch_pending <= 1'b0;
                        tile_ack           <= 1'b1;
                        tile_error         <= 1'b1;
                        tile_fault_addr    <= {32'd0, phy_addr};
                        if (launch_idx == 3'd0) begin
                            state <= EXT_IDLE;
                        end else begin
                            phy_cancel <= 1'b1;
                            state      <= EXT_PHY_FLUSH;
                        end
                    end else begin
                        word_timer <= word_timer + 8'd1;
                    end
                end

                // ============================================================
                // TILE_WAIT — receive 8 burst beats with per-word accounting
                // ============================================================
                EXT_TILE_WAIT: begin
                    if (tile_cancel)
                        tile_cancelled <= 1'b1;

                    if (phy_ack) begin
                        word_timer <= 8'd0;
                        if (tile_cancelled || tile_cancel) begin
                            // Drain the launched burst without reporting
                            // architectural word completions.
                            if (phy_error && (ack_idx != burst_last_r)) begin
                                tile_ack   <= 1'b1;
                                phy_cancel <= 1'b1;
                                state      <= EXT_PHY_FLUSH;
                            end else if (ack_idx == burst_last_r) begin
                                tile_ack <= 1'b1;
                                state    <= EXT_IDLE;
                            end else begin
                                ack_idx <= ack_idx + 3'd1;
                            end
                        end else if (phy_error) begin
                            tile_ack        <= 1'b1;
                            tile_error      <= 1'b1;
                            tile_fault_addr <= {32'd0, burst_addr_r +
                                                {26'd0, ack_idx, 3'b000}};
                            if (ack_idx == burst_last_r) begin
                                state <= EXT_IDLE;
                            end else begin
                                phy_cancel <= 1'b1;
                                state      <= EXT_PHY_FLUSH;
                            end
                        end else begin
                            tile_word_done <= 1'b1;
                            if (!burst_wen_r)
                                tile_rdata[ack_idx*64 +: 64] <= phy_rdata;

                            if (ack_idx == burst_last_r) begin
                                tile_ack <= 1'b1;
                                state    <= EXT_IDLE;
                            end else begin
                                ack_idx <= ack_idx + 3'd1;
                            end
                        end
                    end else if (word_timer == 8'd254) begin
                        phy_launch_pending <= 1'b0;
                        tile_ack           <= 1'b1;
                        if (!(tile_cancelled || tile_cancel)) begin
                            tile_error      <= 1'b1;
                            tile_fault_addr <= {32'd0, burst_addr_r +
                                                {26'd0, ack_idx, 3'b000}};
                        end
                        phy_cancel <= 1'b1;
                        state      <= EXT_PHY_FLUSH;
                    end else begin
                        word_timer <= word_timer + 8'd1;
                    end
                end

                // ============================================================
                // PHY_FLUSH — suppress stale response epoch before reuse
                // ============================================================
                EXT_PHY_FLUSH: begin
                    phy_launch_pending <= 1'b0;
                    phy_cancel         <= 1'b1;
                    // PHY_CANCEL_DONE is a level handshake: while CANCEL is
                    // held, DONE must remain asserted until this edge.  DONE
                    // guarantees PHY_ACK is low and no canceled response can
                    // be emitted later.
                    if (phy_cancel_done) begin
                        phy_cancel <= 1'b0;
                        state      <= EXT_IDLE;
                    end
                end

                default: begin
                    phy_launch_pending <= 1'b0;
                    phy_cancel         <= 1'b1;
                    state              <= EXT_PHY_FLUSH;
                end
            endcase
        end
    end

endmodule
