// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_extmem_arb.v — Client arbiter for the external-memory 64-bit port
// ============================================================================
//
// Places several requesters in front of the CPU/arbiter port of mp64_extmem.
// Client 0 is the core path, the memory subsystem's forward of external
// addresses.  Every further client is a chiplet port, whose bridge has already
// checked the request against the ranges lent to that chiplet.
//
// Client contract (the contract of mp64_extmem's CPU/arbiter port):
//   - REQ is held with a stable payload (including BURST_LEN and BURST_WDATA)
//     until the terminal ACK pulse (ACK && (LAST || ERROR)).
//   - For single-beat accesses (BURST_LEN <= 1), ACK and LAST pulse together
//     for one cycle.  For aligned dword bursts (BURST_LEN in 2..8), ACK pulses
//     once per completed 64-bit word and LAST marks the final word (or ERROR).
//   - A client may withdraw REQ before completion to abandon the access.
//   - REQ returns low for at least one cycle between two transactions.
//
// Hard QoS accounting is strictly per 64-bit word (beat):
//   - Weighted round-robin: a client's weight counts words per turn (weight 0
//     counts as 1).  Granting an N-word burst deducts N words (saturating at 0)
//     from weight_remain so burst clients cannot take N*weight words ahead of
//     other clients.
//   - Bandwidth limit: completed 64-bit beats per epoch of 65,536 cycles.
//     Every acknowledged beat increments bw_cnt by 1, so an 8-word 64-byte
//     burst charges 8 beats against c_bwlimit.  Limit 0 means unlimited.
//
// Timing: an uncontended request reaches the controller in the cycle it is
// raised, and ACK returns to the client in the cycle the controller raises it,
// so the core path keeps the latency it has without the arbiter.  After each
// transaction the controller's request line is held low for one cycle, which
// lets the controller accept a different client's request next.
//
// Coding standard: Verilog-2001, sync reset, non-blocking assigns.
//

module mp64_extmem_arb #(
    parameter N_CLIENTS   = 2,
    parameter CLIENT_BITS = 1      // ceil(log2(N_CLIENTS)), at least 1
)(
    input  wire                     clk,
    input  wire                     rst_n,

    // === Clients (flat-packed, N_CLIENTS wide) ===
    input  wire [N_CLIENTS-1:0]     c_req,
    input  wire [N_CLIENTS*64-1:0]  c_addr,
    input  wire [N_CLIENTS*64-1:0]  c_wdata,
    input  wire [N_CLIENTS-1:0]     c_wen,
    input  wire [N_CLIENTS*2-1:0]   c_size,
    input  wire [N_CLIENTS*4-1:0]   c_burst_len,
    input  wire [N_CLIENTS*512-1:0] c_burst_wdata,
    output wire [N_CLIENTS-1:0]     c_ack,
    output wire [N_CLIENTS-1:0]     c_last,
    output wire [N_CLIENTS-1:0]     c_error,
    output wire [63:0]              c_rdata,     // shared; valid with c_ack

    // === Per-client QoS ===
    input  wire [N_CLIENTS*8-1:0]   c_weight,    // 0 counts as 1
    input  wire [N_CLIENTS*16-1:0]  c_bwlimit,   // 0 = unlimited (64-bit words)

    // === mp64_extmem CPU / arbiter port ===
    output wire                     ext_req,
    output wire [63:0]              ext_addr,
    output wire [63:0]              ext_wdata,
    output wire                     ext_wen,
    output wire [1:0]               ext_size,
    output wire [3:0]               ext_burst_len,
    output wire [511:0]             ext_burst_wdata,
    input  wire [63:0]              ext_rdata,
    input  wire                     ext_ack,
    input  wire                     ext_last,
    input  wire                     ext_error
);

    // ========================================================================
    // State
    // ========================================================================
    reg                   busy;         // a transaction is granted and in flight
    reg                   gap;          // one low cycle after each transaction
    reg [CLIENT_BITS-1:0] grant;        // client of the transaction in flight
    reg [N_CLIENTS-1:0]   served;       // completed; waits for REQ to drop
    reg [CLIENT_BITS-1:0] last_grant;
    reg [7:0]             weight_remain;
    reg [15:0]            epoch_timer;
    reg [15:0]            bw_cnt [0:N_CLIENTS-1];

    // ========================================================================
    // Eligibility: requesting, not already served, inside its bandwidth
    // ========================================================================
    wire [N_CLIENTS-1:0] eligible;
    genvar ei;
    generate
        for (ei = 0; ei < N_CLIENTS; ei = ei + 1) begin : g_elig
            wire [15:0] limit = c_bwlimit[ei*16 +: 16];
            assign eligible[ei] = c_req[ei] && !served[ei] &&
                                  (limit == 16'd0 || bw_cnt[ei] < limit);
        end
    endgenerate

    // ========================================================================
    // Weighted round-robin choice (iterative scan, no `%` operator)
    // ========================================================================
    reg [CLIENT_BITS-1:0] winner;
    reg                   any_eligible;
    integer               rr_i;
    reg [CLIENT_BITS:0]   rr_wide;
    reg [CLIENT_BITS-1:0] rr_candidate;

    always @(*) begin
        winner       = last_grant;
        any_eligible = 1'b0;
        rr_wide      = {(CLIENT_BITS+1){1'b0}};
        rr_candidate = {CLIENT_BITS{1'b0}};
        if (weight_remain != 8'd0 && eligible[last_grant]) begin
            winner       = last_grant;
            any_eligible = 1'b1;
        end else begin
            for (rr_i = 1; rr_i <= N_CLIENTS; rr_i = rr_i + 1) begin
                rr_wide = {1'b0, last_grant} + rr_i[CLIENT_BITS:0];
                if (rr_wide >= N_CLIENTS[CLIENT_BITS:0])
                    rr_wide = rr_wide - N_CLIENTS[CLIENT_BITS:0];
                rr_candidate = rr_wide[CLIENT_BITS-1:0];
                if (!any_eligible && eligible[rr_candidate]) begin
                    winner       = rr_candidate;
                    any_eligible = 1'b1;
                end
            end
        end
    end

    // ========================================================================
    // Request path: the transaction in flight, or uncontended pass-through
    // ========================================================================
    wire                   capture = !busy && !gap && any_eligible;
    wire [CLIENT_BITS-1:0] sel     = busy ? grant : winner;

    assign ext_req         = busy ? c_req[grant] : capture;
    assign ext_addr        = c_addr       [sel*64  +: 64];
    assign ext_wdata       = c_wdata      [sel*64  +: 64];
    assign ext_wen         = c_wen        [sel];
    assign ext_size        = c_size       [sel*2   +: 2];
    assign ext_burst_len   = c_burst_len  [sel*4   +: 4];
    assign ext_burst_wdata = c_burst_wdata[sel*512 +: 512];

    // ========================================================================
    // Response path
    // ========================================================================
    wire beat_done = busy && ext_ack;
    wire complete  = beat_done && (ext_last || ext_error);

    assign c_rdata = ext_rdata;
    genvar ri;
    generate
        for (ri = 0; ri < N_CLIENTS; ri = ri + 1) begin : g_resp
            assign c_ack[ri]   = beat_done && (grant == ri[CLIENT_BITS-1:0]);
            assign c_last[ri]  = complete  && (grant == ri[CLIENT_BITS-1:0]);
            assign c_error[ri] = beat_done && ext_error &&
                                 (grant == ri[CLIENT_BITS-1:0]);
        end
    endgenerate

    // ========================================================================
    // Sequencing (weight charged per 64-bit word)
    // ========================================================================
    wire [7:0] winner_weight_raw = c_weight[winner*8 +: 8];
    wire [7:0] winner_weight     = (winner_weight_raw == 8'd0)
                                   ? 8'd1 : winner_weight_raw;
    wire [3:0] winner_blen_raw   = c_burst_len[winner*4 +: 4];
    wire [1:0] winner_size_raw   = c_size[winner*2 +: 2];
    wire [7:0] winner_words      =
        (winner_size_raw == 2'd3 && winner_blen_raw >= 4'd2)
            ? ((winner_blen_raw > 4'd8) ? 8'd8 : {4'd0, winner_blen_raw})
            : 8'd1;
    wire [7:0] turn_budget       =
        (winner == last_grant && weight_remain != 8'd0)
            ? weight_remain : winner_weight;

    integer si;
    always @(posedge clk) begin
        if (!rst_n) begin
            busy          <= 1'b0;
            gap           <= 1'b0;
            grant         <= {CLIENT_BITS{1'b0}};
            served        <= {N_CLIENTS{1'b0}};
            last_grant    <= {CLIENT_BITS{1'b0}};
            weight_remain <= 8'd0;
        end else begin
            // A served client becomes eligible again once its REQ has dropped.
            for (si = 0; si < N_CLIENTS; si = si + 1)
                if (!c_req[si])
                    served[si] <= 1'b0;

            if (busy) begin
                if (complete) begin
                    // Terminal response.  Hold the client off until it lowers
                    // REQ, so one held request runs exactly once.
                    busy <= 1'b0;
                    gap  <= 1'b1;
                    if (c_req[grant])
                        served[grant] <= 1'b1;
                end else if (!c_req[grant]) begin
                    // Withdrawn before completion.  The controller drains or
                    // flushes any launched burst and returns no ACK for it.
                    busy <= 1'b0;
                    gap  <= 1'b1;
                end
            end else if (gap) begin
                gap <= 1'b0;
            end else if (any_eligible) begin
                busy       <= 1'b1;
                grant      <= winner;
                last_grant <= winner;
                if (turn_budget > winner_words)
                    weight_remain <= turn_budget - winner_words;
                else
                    weight_remain <= 8'd0;
            end
        end
    end

    // ========================================================================
    // Bandwidth accounting: completed 64-bit beats per 65,536-cycle epoch
    // ========================================================================
    // Every acknowledged beat counts as 1 word against bw_cnt[], so an 8-word
    // 64-byte burst charges 8 words.  A beat on the epoch's last cycle counts
    // into the new epoch.
    integer bi;
    always @(posedge clk) begin
        if (!rst_n) begin
            epoch_timer <= 16'd0;
            for (bi = 0; bi < N_CLIENTS; bi = bi + 1)
                bw_cnt[bi] <= 16'd0;
        end else begin
            epoch_timer <= epoch_timer + 16'd1;
            for (bi = 0; bi < N_CLIENTS; bi = bi + 1) begin
                if (epoch_timer == 16'hffff) begin
                    if (beat_done && grant == bi[CLIENT_BITS-1:0])
                        bw_cnt[bi] <= 16'd1;
                    else
                        bw_cnt[bi] <= 16'd0;
                end else if (beat_done && grant == bi[CLIENT_BITS-1:0] &&
                             bw_cnt[bi] != 16'hffff) begin
                    bw_cnt[bi] <= bw_cnt[bi] + 16'd1;
                end
            end
        end
    end

endmodule
