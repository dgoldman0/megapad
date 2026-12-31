// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_bus.v — Multi-Master Bus Arbiter & Address Decoder
// ============================================================================
//
// Routes requests from N_PORTS CPU/DMA masters to two targets:
//   - Memory subsystem (internal BRAM + external forwarding)
//   - MMIO peripherals (decoded by upper address bits)
//
// Arbitration: weighted round-robin with per-core bandwidth limiting.
//   - Each port has a weight (1–255): granted `weight` consecutive beats
//     before the arbiter advances to the next requesting port.
//   - Each port has a bandwidth limit: beats per epoch (65536 cycles).
//     Once exceeded the port is throttled until the epoch resets.
//
// QoS CSRs (sideband write from any core):
//   CSR_QOS_WEIGHT  — packed [7:0] per port (up to 8 ports)
//   CSR_QOS_BWLIMIT — packed [15:0] per port (up to 4 ports)
//
// Protocol (3-state FSM):
//   IDLE      — pick next eligible port; ACCEPT marks the capture edge
//   MMIO_RESP — capture mmio_rdata, assert cpu_ready, return to IDLE
//   MEM_WAIT  — hold mem_req; wait for mem_ack, capture data/response code
// READY is a terminal response-valid pulse and is distinct from ACCEPT.
//
// Coding standard:
//   Verilog-2001 · sync reset · non-blocking assigns · no `%` operator
//

module mp64_bus #(
    parameter N_PORTS          = 4,
    parameter PORT_BITS        = 3, // ceil(log2(N_PORTS)); holds each port
    parameter REQUESTER_ID_BITS = 8,
    // A set bit makes that requester an immutable weight-1, unlimited peer.
    // The production SoC uses this for the appended WOTS DMA requester so a
    // custom/reduced topology cannot accidentally throttle the checked bound.
    parameter [N_PORTS-1:0] FIXED_WEIGHT1_MASK = {N_PORTS{1'b0}}
)(
    input  wire        clk,
    input  wire        rst_n,

    // === CPU master ports (flat-packed, N_PORTS wide) ===
    input  wire [N_PORTS-1:0]      cpu_valid,
    input  wire [N_PORTS*64-1:0]   cpu_addr,
    input  wire [N_PORTS*64-1:0]   cpu_wdata,
    input  wire [N_PORTS-1:0]      cpu_wen,
    input  wire [N_PORTS*2-1:0]    cpu_size,
    input  wire [N_PORTS-1:0]      cpu_port_io,  // port I/O sideband per port
    input  wire [N_PORTS-1:0]      cpu_requester_valid,
    input  wire [N_PORTS*REQUESTER_ID_BITS-1:0]
                                      cpu_requester_id,
    output reg  [N_PORTS*64-1:0]   cpu_rdata,
    output reg  [N_PORTS-1:0]      cpu_ready,
    // ACCEPT is combinationally one-hot during the exact ARB_IDLE capture
    // edge.  READY is the later terminal response-valid pulse.
    output wire [N_PORTS-1:0]      cpu_accept,
    output reg  [N_PORTS*2-1:0]    cpu_resp_code,

    // === Memory subsystem target ===
    output reg         mem_req,
    output reg  [63:0] mem_addr,
    output reg  [63:0] mem_wdata,
    output reg         mem_wen,
    output reg  [1:0]  mem_size,
    input  wire [63:0] mem_rdata,
    input  wire        mem_ack,
    input  wire [1:0]  mem_resp_code,

    // === MMIO peripheral target ===
    output reg         mmio_req,
    output reg  [11:0] mmio_addr,
    output reg  [63:0] mmio_wdata,
    output reg         mmio_wen,
    output reg  [1:0]  mmio_size,
    output reg         mmio_port_io,  // port I/O sideband (from winning CPU)
    output reg         mmio_requester_valid,
    output reg  [REQUESTER_ID_BITS-1:0] mmio_requester_id,
    input  wire [63:0] mmio_rdata,
    input  wire        mmio_ack,

    // === QoS CSR sideband ===
    input  wire        qos_csr_wen,
    input  wire [7:0]  qos_csr_addr,
    input  wire [63:0] qos_csr_wdata,
    output reg  [63:0] qos_csr_rdata,

    // === Bus-error (sticky, per-port) ===
    output reg  [N_PORTS-1:0] bus_err
);

    `include "mp64_pkg.vh"

    // ========================================================================
    // FSM States
    // ========================================================================
    localparam [1:0] ARB_IDLE      = 2'd0;
    localparam [1:0] ARB_MEM_WAIT  = 2'd1;
    localparam [1:0] ARB_MMIO_RESP = 2'd2;

    // Single-arbitration bus-snooped Port I/O chaining mode
    localparam [1:0] SNOOP_NONE    = 2'd0;
    localparam [1:0] SNOOP_OUT     = 2'd1;  // RAM read -> MMIO port write
    localparam [1:0] SNOOP_INP     = 2'd2;  // MMIO port read -> RAM write

    // Timeout limits — configurable at synthesis
    localparam MMIO_TIMEOUT_BITS = 6;  // 63 cycles
    localparam MEM_TIMEOUT_BITS  = 8;  // 255 cycles

    reg [1:0]           arb_state;
    reg [1:0]           snoop_mode;
    reg [2:0]           snoop_port;
    reg [63:0]          snoop_addr;
    reg [1:0]           snoop_size;
    reg                 snoop_req_valid;
    reg [REQUESTER_ID_BITS-1:0] snoop_req_id;
    reg [PORT_BITS-1:0] grant;
    reg [PORT_BITS-1:0] last_grant;
    reg                 served_last;

    // ACK-timeout counters
    reg [MMIO_TIMEOUT_BITS-1:0] mmio_timeout;
    reg [MEM_TIMEOUT_BITS-1:0]  mem_timeout;

    // Sticky bus-error latch (per port) — cleared by CSR write or reset
    reg [N_PORTS-1:0] bus_err_sticky;

    // ========================================================================
    // Unpack per-port signals
    // ========================================================================
    wire [63:0] core_addr  [0:N_PORTS-1];
    wire [63:0] core_wdata [0:N_PORTS-1];
    wire [1:0]  core_size  [0:N_PORTS-1];
    wire        core_pio   [0:N_PORTS-1];
    wire [REQUESTER_ID_BITS-1:0] core_requester_id [0:N_PORTS-1];

    genvar gi;
    generate
        for (gi = 0; gi < N_PORTS; gi = gi + 1) begin : g_unpack
            assign core_addr[gi]  = cpu_addr [gi*64 +: 64];
            assign core_wdata[gi] = cpu_wdata[gi*64 +: 64];
            assign core_size[gi]  = cpu_size [gi*2  +: 2];
            assign core_pio[gi]   = cpu_port_io[gi];
            assign core_requester_id[gi] = cpu_requester_id[
                gi*REQUESTER_ID_BITS +: REQUESTER_ID_BITS];
        end
    endgenerate

    // ========================================================================
    // QoS Registers
    // ========================================================================
    reg [7:0]  qos_weight  [0:N_PORTS-1];
    reg [15:0] qos_bwlimit [0:N_PORTS-1];
    reg [15:0] qos_bw_cnt  [0:N_PORTS-1];
    reg [7:0]  weight_remain;
    reg [15:0] epoch_timer;

    integer qi;
    always @(posedge clk) begin
        if (!rst_n) begin
            for (qi = 0; qi < N_PORTS; qi = qi + 1) begin
                qos_weight[qi]  <= 8'd1;
                qos_bwlimit[qi] <= 16'd0;
            end
            epoch_timer    <= 16'd0;
            qos_csr_rdata  <= 64'd0;
        end else begin
            // Epoch timer.  Bandwidth-counter rollover and completion
            // accounting have their single sequential owner below.
            epoch_timer <= epoch_timer + 16'd1;

            // CSR writes
            if (qos_csr_wen) begin
                case (qos_csr_addr)
                    CSR_QOS_WEIGHT: begin
                        for (qi = 0; qi < N_PORTS && qi < 8; qi = qi + 1)
                            if (!FIXED_WEIGHT1_MASK[qi])
                                qos_weight[qi] <=
                                    (qos_csr_wdata[qi*8 +: 8] == 8'd0)
                                    ? 8'd1
                                    : qos_csr_wdata[qi*8 +: 8];
                    end
                    CSR_QOS_BWLIMIT: begin
                        for (qi = 0; qi < N_PORTS && qi < 4; qi = qi + 1)
                            if (!FIXED_WEIGHT1_MASK[qi])
                                qos_bwlimit[qi] <=
                                    qos_csr_wdata[qi*16 +: 16];
                    end
                    CSR_BUS_ERR: ; // W1C is owned by the arbiter FSM below.
                    default: ;
                endcase
            end

            // CSR read mux
            begin : qos_rd_blk
                reg [63:0] w_pack, bw_pack;
                w_pack  = 64'd0;
                bw_pack = 64'd0;
                for (qi = 0; qi < N_PORTS && qi < 8; qi = qi + 1)
                    w_pack[qi*8 +: 8] = FIXED_WEIGHT1_MASK[qi]
                                             ? 8'd1 : qos_weight[qi];
                for (qi = 0; qi < N_PORTS && qi < 4; qi = qi + 1)
                    bw_pack[qi*16 +: 16] = FIXED_WEIGHT1_MASK[qi]
                                               ? 16'd0 : qos_bwlimit[qi];
                case (qos_csr_addr)
                    CSR_QOS_WEIGHT:  qos_csr_rdata <= w_pack;
                    CSR_QOS_BWLIMIT: qos_csr_rdata <= bw_pack;
                    CSR_BUS_ERR:     qos_csr_rdata <= {{(64-N_PORTS){1'b0}}, bus_err_sticky};
                    default:         qos_csr_rdata <= 64'd0;
                endcase
            end
        end
    end

    // A captured target response consumes bandwidth; a watchdog-generated
    // timeout does not.  Synchronize the 65536-cycle epoch first, then count a
    // same-edge acknowledged response into the new epoch.  This block is the
    // sole sequential owner of qos_bw_cnt[] so synthesis never has to resolve
    // reset/rollover writes against terminal-response increments.
    wire qos_counted_completion =
        (arb_state == ARB_MMIO_RESP && mmio_ack) ||
        (arb_state == ARB_MEM_WAIT && mem_ack);

    integer bi;
    always @(posedge clk) begin
        if (!rst_n) begin
            for (bi = 0; bi < N_PORTS; bi = bi + 1)
                qos_bw_cnt[bi] <= 16'd0;
        end else begin
            for (bi = 0; bi < N_PORTS; bi = bi + 1) begin
                if (epoch_timer == 16'hffff) begin
                    if (qos_counted_completion &&
                        grant == bi[PORT_BITS-1:0])
                        qos_bw_cnt[bi] <= 16'd1;
                    else
                        qos_bw_cnt[bi] <= 16'd0;
                end else if (qos_counted_completion &&
                             grant == bi[PORT_BITS-1:0]) begin
                    qos_bw_cnt[bi] <= qos_bw_cnt[bi] + 16'd1;
                end
            end
        end
    end

    // ========================================================================
    // Eligibility (valid + not BW-throttled)
    // ========================================================================
    wire [N_PORTS-1:0] eligible;
    genvar ei;
    generate
        for (ei = 0; ei < N_PORTS; ei = ei + 1) begin : g_elig
            assign eligible[ei] = cpu_valid[ei] &&
                (FIXED_WEIGHT1_MASK[ei] || qos_bwlimit[ei] == 16'd0 ||
                 qos_bw_cnt[ei] < qos_bwlimit[ei]);
        end
    endgenerate

    // ========================================================================
    // Weighted Round-Robin Next-Grant
    // ========================================================================
    // Uses iterative scan instead of `%` operator.
    reg [PORT_BITS-1:0] next_grant;
    reg                 any_request;

    integer rr_i;
    reg [PORT_BITS-1:0] rr_candidate;
    reg [PORT_BITS:0]   rr_candidate_wide;

    always @(*) begin
        next_grant       = last_grant;
        any_request      = 1'b0;
        rr_candidate     = {PORT_BITS{1'b0}};
        rr_candidate_wide = {(PORT_BITS+1){1'b0}};

        // Current port still has weight budget and is eligible?
        if (weight_remain > 8'd0 && eligible[last_grant]) begin
            next_grant  = last_grant;
            any_request = 1'b1;
        end else begin
            // Scan for next eligible port (round-robin)
            for (rr_i = 1; rr_i <= N_PORTS; rr_i = rr_i + 1) begin
                // Synthesisable wrap-around without %.  Preserve one extra
                // bit until after subtraction so a non-power-of-two fabric
                // cannot lose high ports when last_grant + rr_i crosses the
                // PORT_BITS boundary (the integrated SoC has ten ports).
                rr_candidate_wide =
                    {1'b0, last_grant} + rr_i[PORT_BITS:0];
                if (rr_candidate_wide >= N_PORTS[PORT_BITS:0])
                    rr_candidate_wide =
                        rr_candidate_wide - N_PORTS[PORT_BITS:0];
                rr_candidate = rr_candidate_wide[PORT_BITS-1:0];
                if (!any_request && eligible[rr_candidate]) begin
                    next_grant  = rr_candidate;
                    any_request = 1'b1;
                end
            end
        end
    end

    // ========================================================================
    // MMIO detection — addr[63:32] == 0xFFFF_FF00
    // ========================================================================
    wire is_mmio = (core_addr[next_grant][63:32] == MP64_MMIO_HI);

    // Request capture is a ready/valid edge, not a delayed notification.  This
    // distinction lets an aborting requester give capture priority over a
    // same-edge cancellation and drain the now-irrevocable terminal response.
    wire capture_request = rst_n && arb_state == ARB_IDLE && any_request &&
                           !(served_last && next_grant == last_grant);

    genvar ai;
    generate
        for (ai = 0; ai < N_PORTS; ai = ai + 1) begin : g_accept
            assign cpu_accept[ai] = capture_request &&
                                    (next_grant == ai[PORT_BITS-1:0]);
        end
    endgenerate

    // ========================================================================
    // Main Arbiter FSM
    // ========================================================================
    always @(posedge clk) begin
        if (!rst_n) begin
            arb_state     <= ARB_IDLE;
            snoop_mode    <= SNOOP_NONE;
            snoop_port    <= 3'd0;
            snoop_addr    <= 64'd0;
            snoop_size    <= 2'd0;
            snoop_req_valid <= 1'b0;
            snoop_req_id  <= {REQUESTER_ID_BITS{1'b0}};
            grant         <= {PORT_BITS{1'b0}};
            last_grant    <= {PORT_BITS{1'b0}};
            served_last   <= 1'b0;
            weight_remain <= 8'd1;
            mem_req       <= 1'b0;
            mmio_req      <= 1'b0;
            cpu_ready     <= {N_PORTS{1'b0}};
            cpu_resp_code <= {(N_PORTS*2){1'b0}};
            cpu_rdata     <= {(N_PORTS*64){1'b0}};
            mem_addr      <= 64'd0;
            mem_wdata     <= 64'd0;
            mem_wen       <= 1'b0;
            mem_size      <= 2'd0;
            mmio_addr     <= 12'd0;
            mmio_wdata    <= 64'd0;
            mmio_wen      <= 1'b0;
            mmio_size     <= 2'd0;
            mmio_port_io  <= 1'b0;
            mmio_requester_valid <= 1'b0;
            mmio_requester_id <= {REQUESTER_ID_BITS{1'b0}};
            mmio_timeout  <= {MMIO_TIMEOUT_BITS{1'b0}};
            mem_timeout   <= {MEM_TIMEOUT_BITS{1'b0}};
            bus_err       <= {N_PORTS{1'b0}};
            bus_err_sticky <= {N_PORTS{1'b0}};
        end else begin
            // Default: clear bus_err pulses each cycle
            bus_err <= {N_PORTS{1'b0}};
            // Default: clear ready pulses each cycle
            cpu_ready <= {N_PORTS{1'b0}};
            cpu_resp_code <= {(N_PORTS*2){1'b0}};

            // One sequential owner for the sticky error latch.  A terminal
            // error later in this block wins over a same-cycle W1C request.
            if (qos_csr_wen && qos_csr_addr == CSR_BUS_ERR)
                bus_err_sticky <= bus_err_sticky &
                                  ~qos_csr_wdata[N_PORTS-1:0];

            case (arb_state)

                // ====================================================
                // IDLE — select next eligible port, register request
                // ====================================================
                ARB_IDLE: begin
                    mem_req  <= 1'b0;
                    mmio_req <= 1'b0;

                    if (capture_request) begin

                        grant       <= next_grant;
                        served_last <= 1'b0;

                        // Update weight counter
                        if (next_grant == last_grant && weight_remain > 8'd0)
                            weight_remain <= weight_remain - 8'd1;
                        else if (FIXED_WEIGHT1_MASK[next_grant])
                            weight_remain <= 8'd0;
                        else
                            weight_remain <= qos_weight[next_grant] - 8'd1;

                        if (core_pio[next_grant] && !is_mmio) begin
                            if (!cpu_wen[next_grant]) begin
                                // Snooped OUT: read memory, then pipe straight
                                // into remapped MMIO port without re-arbitrating.
                                snoop_mode      <= SNOOP_OUT;
                                snoop_port      <= core_wdata[next_grant][2:0];
                                snoop_size      <= core_size[next_grant];
                                snoop_req_valid <= cpu_requester_valid[next_grant];
                                snoop_req_id    <= core_requester_id[next_grant];
                                mem_req         <= 1'b1;
                                mem_addr        <= core_addr[next_grant];
                                mem_wdata       <= 64'd0;
                                mem_wen         <= 1'b0;
                                mem_size        <= core_size[next_grant];
                                arb_state       <= ARB_MEM_WAIT;
                            end else begin
                                // Snooped INP: read remapped MMIO port, then
                                // pipe straight into memory without re-arbitrating.
                                snoop_mode      <= SNOOP_INP;
                                snoop_addr      <= core_addr[next_grant];
                                snoop_size      <= core_size[next_grant];
                                mmio_req        <= 1'b1;
                                mmio_addr       <= {core_wdata[next_grant][2:0], 9'd0};
                                mmio_wdata      <= 64'd0;
                                mmio_wen        <= 1'b0;
                                mmio_size       <= core_size[next_grant];
                                mmio_port_io    <= 1'b1;
                                mmio_requester_valid <=
                                    cpu_requester_valid[next_grant];
                                mmio_requester_id <=
                                    core_requester_id[next_grant];
                                arb_state       <= ARB_MMIO_RESP;
                            end
                        end else if (is_mmio) begin
                            snoop_mode    <= SNOOP_NONE;
                            mmio_req      <= 1'b1;
                            mmio_addr     <= core_addr[next_grant][11:0];
                            mmio_wdata    <= core_wdata[next_grant];
                            mmio_wen      <= cpu_wen[next_grant];
                            mmio_size     <= core_size[next_grant];
                            mmio_port_io  <= core_pio[next_grant];
                            mmio_requester_valid <=
                                cpu_requester_valid[next_grant];
                            mmio_requester_id <=
                                core_requester_id[next_grant];
                            arb_state     <= ARB_MMIO_RESP;
                        end else begin
                            snoop_mode <= SNOOP_NONE;
                            mem_req    <= 1'b1;
                            mem_addr   <= core_addr[next_grant];
                            mem_wdata  <= core_wdata[next_grant];
                            mem_wen    <= cpu_wen[next_grant];
                            mem_size   <= core_size[next_grant];
                            arb_state  <= ARB_MEM_WAIT;
                        end
                    end else begin
                        served_last <= 1'b0;
                    end
                end

                // ====================================================
                // MMIO_RESP — peripheral responds in 1 cycle
                //   Timeout: if no mmio_ack within 2^MMIO_TIMEOUT_BITS-1
                //   cycles, return sentinel + fire bus_err for the port.
                // ====================================================
                ARB_MMIO_RESP: begin
                    if (mmio_ack) begin
                        if (snoop_mode == SNOOP_INP) begin
                            // Snooped INP leg 1 -> leg 2: pipe MMIO read data
                            // straight into memory while preserving cpu_rdata.
                            cpu_rdata[grant*64 +: 64] <= mmio_rdata;
                            mmio_req                  <= 1'b0;
                            mmio_port_io              <= 1'b0;
                            mmio_requester_valid      <= 1'b0;
                            mmio_requester_id         <=
                                {REQUESTER_ID_BITS{1'b0}};
                            mmio_timeout              <= {MMIO_TIMEOUT_BITS{1'b0}};
                            mem_req                   <= 1'b1;
                            mem_addr                  <= snoop_addr;
                            mem_wdata                 <= mmio_rdata;
                            mem_wen                   <= 1'b1;
                            mem_size                  <= snoop_size;
                            snoop_mode                <= SNOOP_NONE;
                            arb_state                 <= ARB_MEM_WAIT;
                        end else begin
                            if (!mmio_wen)
                                cpu_rdata[grant*64 +: 64] <= mmio_rdata;
                            cpu_ready[grant]          <= 1'b1;
                            cpu_resp_code[grant*2 +: 2] <= BUS_RESP_OK;
                            last_grant                <= grant;
                            mmio_req                  <= 1'b0;
                            mmio_port_io              <= 1'b0;
                            mmio_requester_valid      <= 1'b0;
                            mmio_requester_id         <=
                                {REQUESTER_ID_BITS{1'b0}};
                            served_last               <= 1'b1;
                            mmio_timeout              <= {MMIO_TIMEOUT_BITS{1'b0}};
                            snoop_mode                <= SNOOP_NONE;
                            arb_state                 <= ARB_IDLE;
                        end
                    end else if (&mmio_timeout) begin
                        // Timeout — return sentinel, signal error
                        cpu_rdata[grant*64 +: 64] <= 64'hDEAD_DEAD_DEAD_DEAD;
                        cpu_ready[grant]          <= 1'b1;
                        cpu_resp_code[grant*2 +: 2] <=
                            BUS_RESP_TARGET_FAULT;
                        bus_err[grant]            <= 1'b1;
                        bus_err_sticky[grant]     <= 1'b1;
                        last_grant                <= grant;
                        mmio_req                  <= 1'b0;
                        mmio_port_io              <= 1'b0;
                        mmio_requester_valid      <= 1'b0;
                        mmio_requester_id         <=
                            {REQUESTER_ID_BITS{1'b0}};
                        served_last               <= 1'b1;
                        mmio_timeout              <= {MMIO_TIMEOUT_BITS{1'b0}};
                        snoop_mode                <= SNOOP_NONE;
                        arb_state                 <= ARB_IDLE;
                    end else begin
                        mmio_timeout <= mmio_timeout + 1;
                    end
                end

                // ====================================================
                // MEM_WAIT — hold mem_req until memory acks
                //   Timeout: if no mem_ack within 2^MEM_TIMEOUT_BITS-1
                //   cycles, return sentinel + fire bus_err for the port.
                // ====================================================
                ARB_MEM_WAIT: begin
                    if (mem_ack) begin
                        if (snoop_mode == SNOOP_OUT &&
                            mem_resp_code == BUS_RESP_OK) begin
                            // Snooped OUT leg 1 -> leg 2: pipe memory data
                            // straight into MMIO port while preserving cpu_rdata.
                            cpu_rdata[grant*64 +: 64] <= mem_rdata;
                            mem_req                   <= 1'b0;
                            mem_timeout               <= {MEM_TIMEOUT_BITS{1'b0}};
                            mmio_req                  <= 1'b1;
                            mmio_addr                 <= {snoop_port, 9'd0};
                            mmio_wdata                <= mem_rdata;
                            mmio_wen                  <= 1'b1;
                            mmio_size                 <= snoop_size;
                            mmio_port_io              <= 1'b1;
                            mmio_requester_valid      <= snoop_req_valid;
                            mmio_requester_id         <= snoop_req_id;
                            snoop_mode                <= SNOOP_NONE;
                            arb_state                 <= ARB_MMIO_RESP;
                        end else begin
                            if (!mem_wen)
                                cpu_rdata[grant*64 +: 64] <= mem_rdata;
                            cpu_ready[grant]          <= 1'b1;
                            cpu_resp_code[grant*2 +: 2] <= mem_resp_code;
                            if (mem_resp_code != BUS_RESP_OK) begin
                                bus_err[grant]        <= 1'b1;
                                bus_err_sticky[grant] <= 1'b1;
                            end
                            last_grant                <= grant;
                            mem_req                   <= 1'b0;
                            served_last               <= 1'b1;
                            mem_timeout               <= {MEM_TIMEOUT_BITS{1'b0}};
                            snoop_mode                <= SNOOP_NONE;
                            arb_state                 <= ARB_IDLE;
                        end
                    end else if (&mem_timeout) begin
                        // Timeout — return sentinel, signal error
                        cpu_rdata[grant*64 +: 64] <= 64'hDEAD_DEAD_DEAD_DEAD;
                        cpu_ready[grant]          <= 1'b1;
                        cpu_resp_code[grant*2 +: 2] <=
                            BUS_RESP_MEM_TIMEOUT;
                        bus_err[grant]            <= 1'b1;
                        bus_err_sticky[grant]     <= 1'b1;
                        last_grant                <= grant;
                        mem_req                   <= 1'b0;
                        served_last               <= 1'b1;
                        mem_timeout               <= {MEM_TIMEOUT_BITS{1'b0}};
                        snoop_mode                <= SNOOP_NONE;
                        arb_state                 <= ARB_IDLE;
                    end else begin
                        mem_timeout <= mem_timeout + 1;
                    end
                end

                default: arb_state <= ARB_IDLE;
            endcase
        end
    end

endmodule
