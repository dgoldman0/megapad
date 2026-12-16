// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_memory.v — Megapad-64 Banked Memory Subsystem (Portable)
// ============================================================================
//
// 4-bank architecture, 4 MiB total internal BRAM.
//
//   Bank 0 (1 MiB):  System at 0x0000_0000 – 0x000F_FFFF.
//   VRAM   (4 MiB):  FB     at 0xFF00_0000 – 0xFF3F_FFFF  (→ ext mem PHY).
//   Bank 1 (1 MiB):  HBW    at 0xFFD0_0000 – 0xFFDF_FFFF.
//   Bank 2 (1 MiB):  HBW    at 0xFFE0_0000 – 0xFFEF_FFFF.
//   Bank 3 (1 MiB):  HBW    at 0xFFF0_0000 – 0xFFFF_FFFF.
//
// Port A (tile):  512-bit single-cycle (1-cycle SRAM latency).
// Port B (CPU):   64-bit w/ sub-word RMW for byte/half/word writes.
//
// Uses mp64_sram_dp primitives — no vendor RAM attributes.
// Each bank holds BANK_DEPTH rows; an address past a bank's rows inside its
// 1 MiB slot belongs to no bank.  The CPU port forwards external memory and
// the video window to the external controller, and answers every other
// address with CPU_FAULT beside its ACK, touching nothing: the address lies
// outside the machine's memory map, and the bus ends the access as a bus
// fault.  The tile port answers an address outside the banks with
// TILE_ERROR the same way.
//
// Timing:
//   Reads:              2 cycles (request + SRAM pipeline)
//   Dword writes:       2 cycles
//   Sub-word writes:    3 cycles (read-modify-write)
//   Tile (512b):        2 cycles
//   External forward:   variable (waits for ext_ack)
//   Outside the map:    1 cycle (CPU_FAULT with the ACK)
//
// Coding standard: Verilog-2001, sync reset, non-blocking assigns.
//

module mp64_memory #(
    parameter BANK_DEPTH  = 16384,    // rows per bank (@ 512-bit each)
    parameter ADDR_W_TILE = 14,       // log2(BANK_DEPTH)
    parameter ADDR_W_CPU  = 17,       // log2(BANK_DEPTH * 8)
    // The windows the CPU port forwards to the external controller.
    parameter [63:0] EXT_BASE   = 64'h0000_0000_0010_0000,
    parameter [63:0] EXT_LIMIT  = 64'h0000_0000_FF00_0000,
    parameter [63:0] VRAM_BASE  = 64'h0000_0000_FF00_0000,
    parameter [63:0] VRAM_LIMIT = 64'h0000_0000_FF40_0000
)(
    input  wire         clk,
    input  wire         rst_n,

    // === CPU port (64-bit) ===
    input  wire         cpu_req,
    input  wire [63:0]  cpu_addr,
    input  wire [63:0]  cpu_wdata,
    input  wire         cpu_wen,
    input  wire [1:0]   cpu_size,
    output reg  [63:0]  cpu_rdata,
    output reg          cpu_ack,
    // Pulses with CPU_ACK when the address lies outside the memory map.
    output reg          cpu_fault,

    // === Tile port (512-bit) ===
    input  wire         tile_req,
    input  wire [31:0]  tile_addr,
    input  wire         tile_wen,
    input  wire [511:0] tile_wdata,
    output reg          tile_accept,
    output reg  [511:0] tile_rdata,
    output reg          tile_ack,
    output reg          tile_error,
    output reg  [63:0]  tile_fault_addr,

    // === External memory forward ===
    output reg          ext_req,
    output reg  [63:0]  ext_addr,
    output reg  [63:0]  ext_wdata,
    output reg          ext_wen,
    output reg  [1:0]   ext_size,
    input  wire [63:0]  ext_rdata,
    input  wire         ext_ack
);

    `include "mp64_pkg.vh"

    // ========================================================================
    // CPU FSM states
    // ========================================================================
    localparam [2:0] MEM_IDLE       = 3'd0;
    localparam [2:0] MEM_CPU_RESP   = 3'd1;
    localparam [2:0] MEM_CPU_RMW    = 3'd2;
    localparam [2:0] MEM_EXT_WAIT   = 3'd3;
    localparam [2:0] MEM_EXT_CANCEL = 3'd4;

    reg [2:0] cpu_state;
    // The upstream bus holds cpu_req through the cycle in which it observes
    // registered cpu_ack.  Remember the accepted request until cpu_req is
    // sampled low so returning to MEM_IDLE cannot execute it a second time.
    reg       cpu_req_seen;

    // Bytes held by one bank.  A bank fills the low part of its 1 MiB slot.
    localparam [20:0] BANK_BYTES = BANK_DEPTH * 64;

    // ========================================================================
    // Bank address decode — Tile port
    // ========================================================================
    wire tile_in_bank  = ({1'b0, tile_addr[19:0]} < BANK_BYTES);
    wire tile_is_bank0 = (tile_addr[31:20] == 12'd0) && tile_in_bank;
    wire tile_is_hbw   = (tile_addr[31:20] >= 12'hFFD) && tile_in_bank;
    wire tile_is_valid = tile_is_bank0 || tile_is_hbw;
    wire [1:0] tile_bank_sel = tile_is_hbw ? tile_addr[21:20] : 2'd0;

    // ========================================================================
    // Address decode — CPU port: a bank, a forwarded window, or no memory
    // ========================================================================
    wire cpu_in_bank     = ({1'b0, cpu_addr[19:0]} < BANK_BYTES);
    wire cpu_is_bank0    = (cpu_addr[63:20] == 44'd0) && cpu_in_bank;
    wire cpu_is_hbw      = (cpu_addr[63:32] == 32'd0) &&
                           (cpu_addr[31:20] >= 12'hFFD) && cpu_in_bank;
    wire cpu_is_internal = cpu_is_bank0 || cpu_is_hbw;
    wire cpu_is_forwarded =
        ((cpu_addr >= EXT_BASE)  && (cpu_addr < EXT_LIMIT)) ||
        ((cpu_addr >= VRAM_BASE) && (cpu_addr < VRAM_LIMIT));
    wire [1:0] cpu_bank_sel = cpu_is_hbw ? cpu_addr[21:20] : 2'd0;

    // ========================================================================
    // SRAM bank instances — 4 × mp64_sram_dp
    // ========================================================================
    // Port A: tile (512b), address = addr[19:6]
    // Port B: CPU  (64b),  address = addr[19:3]

    wire [511:0] bank_a_rdata [0:3];
    wire [63:0]  bank_b_rdata [0:3];

    // SRAM control — per bank
    wire [3:0]   bank_a_ce;
    wire [3:0]   bank_a_we;
    wire [3:0]   bank_b_ce;
    wire [3:0]   bank_b_we;

    // Shared addresses (only one bank is enabled per port)
    wire [ADDR_W_TILE-1:0] sram_tile_addr = tile_addr[19:6];
    wire [ADDR_W_CPU-1:0]  sram_cpu_addr  = cpu_addr[19:3];

    // CPU write data — either direct or merged (driven by FSM)
    reg  [63:0]  cpu_wdata_mux;

    genvar bi;
    generate
        for (bi = 0; bi < 4; bi = bi + 1) begin : g_bank
            mp64_sram_dp #(
                .ADDR_W_A (ADDR_W_TILE),
                .DATA_W_A (512),
                .ADDR_W_B (ADDR_W_CPU),
                .DATA_W_B (64),
                .DEPTH_A  (BANK_DEPTH)
            ) u_sram (
                .clk    (clk),
                .rst_n  (rst_n),
                .a_ce   (bank_a_ce[bi]),
                .a_we   (bank_a_we[bi]),
                .a_addr (sram_tile_addr),
                .a_wdata(tile_wdata),
                .a_rdata(bank_a_rdata[bi]),
                .b_ce   (bank_b_ce[bi]),
                .b_we   (bank_b_we[bi]),
                .b_addr (sram_cpu_addr),
                .b_wdata(cpu_wdata_mux),
                .b_rdata(bank_b_rdata[bi])
            );
        end
    endgenerate

    // ========================================================================
    // Tile port — pipelined (1-cycle SRAM latency)
    // ========================================================================
    // Accept new request only when not already processing one.

    // The target accepts both valid and invalid requests.  Invalid addresses
    // complete through the same registered response path so no requester can
    // hang waiting for an address decode that silently dropped its pulse.
    wire tile_start = tile_req && !tile_req_seen && !tile_active;

    reg        tile_active;
    reg        tile_req_seen;
    reg        tile_valid_r;
    reg [1:0]  tile_bank_sel_r;
    reg [63:0] tile_fault_addr_r;

    always @(posedge clk) begin
        if (!rst_n) begin
            tile_active     <= 1'b0;
            tile_req_seen   <= 1'b0;
            tile_valid_r    <= 1'b0;
            tile_bank_sel_r <= 2'd0;
            tile_fault_addr_r <= 64'd0;
            tile_accept     <= 1'b0;
            tile_ack        <= 1'b0;
            tile_error      <= 1'b0;
            tile_fault_addr <= 64'd0;
            tile_rdata      <= 512'd0;
        end else begin
            tile_active <= tile_start;
            tile_accept <= tile_start;
            tile_ack    <= 1'b0;
            tile_error  <= 1'b0;
            tile_fault_addr <= 64'd0;

            if (!tile_req)
                tile_req_seen <= 1'b0;

            if (tile_start) begin
                tile_req_seen     <= 1'b1;
                tile_valid_r      <= tile_is_valid;
                tile_bank_sel_r <= tile_bank_sel;
                tile_fault_addr_r <=
                    {32'd0, tile_addr[31:6], 6'b000000};
            end

            if (tile_active) begin
                tile_ack        <= 1'b1;
                tile_error      <= !tile_valid_r;
                tile_fault_addr <= tile_valid_r ? 64'd0
                                                : tile_fault_addr_r;
                if (tile_valid_r) begin
                    case (tile_bank_sel_r)
                        2'd0: tile_rdata <= bank_a_rdata[0];
                        2'd1: tile_rdata <= bank_a_rdata[1];
                        2'd2: tile_rdata <= bank_a_rdata[2];
                        2'd3: tile_rdata <= bank_a_rdata[3];
                    endcase
                end
            end
        end
    end

    // Tile SRAM enables (active during start cycle only)
    assign bank_a_ce[0] = tile_start && tile_is_valid &&
                          (tile_bank_sel == 2'd0);
    assign bank_a_ce[1] = tile_start && tile_is_valid &&
                          (tile_bank_sel == 2'd1);
    assign bank_a_ce[2] = tile_start && tile_is_valid &&
                          (tile_bank_sel == 2'd2);
    assign bank_a_ce[3] = tile_start && tile_is_valid &&
                          (tile_bank_sel == 2'd3);

    assign bank_a_we[0] = bank_a_ce[0] && tile_wen;
    assign bank_a_we[1] = bank_a_ce[1] && tile_wen;
    assign bank_a_we[2] = bank_a_ce[2] && tile_wen;
    assign bank_a_we[3] = bank_a_ce[3] && tile_wen;

    // ========================================================================
    // CPU port — FSM
    // ========================================================================
    wire cpu_start_internal = cpu_req && !cpu_req_seen && cpu_is_internal &&
                              (cpu_state == MEM_IDLE);
    wire cpu_start_external = cpu_req && !cpu_req_seen && !cpu_is_internal &&
                              cpu_is_forwarded && (cpu_state == MEM_IDLE);
    wire cpu_start_unmapped = cpu_req && !cpu_req_seen && !cpu_is_internal &&
                              !cpu_is_forwarded && (cpu_state == MEM_IDLE);
    wire cpu_is_subword     = (cpu_size != BUS_DWORD);

    // CPU SRAM read data — mux from selected bank
    reg [63:0] cpu_bank_rdata;
    reg [1:0]  cpu_bank_sel_r;

    always @(*) begin
        case (cpu_bank_sel_r)
            2'd0: cpu_bank_rdata = bank_b_rdata[0];
            2'd1: cpu_bank_rdata = bank_b_rdata[1];
            2'd2: cpu_bank_rdata = bank_b_rdata[2];
            2'd3: cpu_bank_rdata = bank_b_rdata[3];
        endcase
    end

    // Sub-word merge logic — compute merged 64-bit word
    reg [63:0] merged_word;
    always @(*) begin
        merged_word = cpu_bank_rdata;  // default = read-back
        case (cpu_size)
            BUS_BYTE: merged_word[cpu_addr[2:0]*8  +: 8]  = cpu_wdata[7:0];
            BUS_HALF: merged_word[cpu_addr[2:1]*16 +: 16] = cpu_wdata[15:0];
            BUS_WORD: merged_word[cpu_addr[2]*32   +: 32] = cpu_wdata[31:0];
            default:  merged_word = cpu_wdata;
        endcase
    end

    // CPU write data MUX: direct or merged (based on FSM state)
    always @(*) begin
        if (cpu_state == MEM_CPU_RMW)
            cpu_wdata_mux = merged_word;
        else
            cpu_wdata_mux = cpu_wdata;
    end

    // CPU SRAM bank enables
    // Active during: IDLE→start (read or dword write), and RMW→write-back
    // In IDLE, use combinational bank select (cpu_bank_sel);
    // in RMW, use registered (cpu_bank_sel_r) which was set during IDLE.
    reg  cpu_sram_ce;
    reg  cpu_sram_we;

    wire [1:0] active_cpu_bank = (cpu_state == MEM_IDLE) ? cpu_bank_sel
                                                         : cpu_bank_sel_r;

    assign bank_b_ce[0] = cpu_sram_ce && (active_cpu_bank == 2'd0);
    assign bank_b_ce[1] = cpu_sram_ce && (active_cpu_bank == 2'd1);
    assign bank_b_ce[2] = cpu_sram_ce && (active_cpu_bank == 2'd2);
    assign bank_b_ce[3] = cpu_sram_ce && (active_cpu_bank == 2'd3);

    assign bank_b_we[0] = cpu_sram_we && (active_cpu_bank == 2'd0);
    assign bank_b_we[1] = cpu_sram_we && (active_cpu_bank == 2'd1);
    assign bank_b_we[2] = cpu_sram_we && (active_cpu_bank == 2'd2);
    assign bank_b_we[3] = cpu_sram_we && (active_cpu_bank == 2'd3);

    // Track whether current response is a read (need to capture rdata)
    reg cpu_is_read_r;

    // CPU FSM
    always @(posedge clk) begin
        if (!rst_n) begin
            cpu_state      <= MEM_IDLE;
            cpu_req_seen   <= 1'b0;
            cpu_ack        <= 1'b0;
            cpu_fault      <= 1'b0;
            cpu_rdata      <= 64'd0;
            cpu_bank_sel_r <= 2'd0;
            cpu_is_read_r  <= 1'b0;
            ext_req        <= 1'b0;
            ext_addr       <= 64'd0;
            ext_wdata      <= 64'd0;
            ext_wen        <= 1'b0;
            ext_size       <= 2'd0;
        end else begin
            cpu_ack       <= 1'b0;
            cpu_fault     <= 1'b0;

            if (!cpu_req)
                cpu_req_seen <= 1'b0;

            case (cpu_state)

                // ============================================================
                // IDLE — accept new CPU request
                // ============================================================
                MEM_IDLE: begin
                    if (cpu_start_internal) begin
                        cpu_req_seen   <= 1'b1;
                        cpu_bank_sel_r <= cpu_bank_sel;

                        if (cpu_wen && cpu_is_subword) begin
                            // Sub-word write: read first for RMW
                            cpu_is_read_r <= 1'b0;
                            cpu_state     <= MEM_CPU_RMW;
                        end else begin
                            // Read or dword write
                            cpu_is_read_r <= !cpu_wen;
                            cpu_state     <= MEM_CPU_RESP;
                        end
                    end else if (cpu_start_external) begin
                        cpu_req_seen <= 1'b1;
                        ext_req   <= 1'b1;
                        ext_addr  <= cpu_addr;
                        ext_wdata <= cpu_wdata;
                        ext_wen   <= cpu_wen;
                        ext_size  <= cpu_size;
                        cpu_state <= MEM_EXT_WAIT;
                    end else if (cpu_start_unmapped) begin
                        // No memory answers here: fault without touching
                        // any bank or the external controller.
                        cpu_req_seen <= 1'b1;
                        cpu_ack      <= 1'b1;
                        cpu_fault    <= 1'b1;
                        cpu_rdata    <= 64'd0;
                    end
                end

                // ============================================================
                // CPU_RESP — SRAM data valid; capture rdata or ack write
                // ============================================================
                MEM_CPU_RESP: begin
                    cpu_ack <= 1'b1;
                    if (cpu_is_read_r)
                        cpu_rdata <= cpu_bank_rdata;
                    cpu_state <= MEM_IDLE;
                end

                // ============================================================
                // CPU_RMW — SRAM read data for sub-word write; merge & write
                // ============================================================
                MEM_CPU_RMW: begin
                    // merged_word is computed combinationally from
                    // cpu_bank_rdata and cpu_wdata.
                    // cpu_wdata_mux selects merged_word when state==RMW.
                    cpu_state     <= MEM_CPU_RESP;
                end

                // ============================================================
                // EXT_WAIT — waiting for external memory ack
                // ============================================================
                MEM_EXT_WAIT: begin
                    if (!cpu_req) begin
                        // The bus can withdraw a request after its own timeout.
                        // Cancel downstream and drain any late ACK before the
                        // next external transaction is eligible.
                        ext_req   <= 1'b0;
                        cpu_state <= MEM_EXT_CANCEL;
                    end else if (ext_ack) begin
                        ext_req   <= 1'b0;
                        cpu_ack   <= 1'b1;
                        cpu_rdata <= ext_rdata;
                        cpu_state <= MEM_IDLE;
                    end
                end

                MEM_EXT_CANCEL: begin
                    ext_req <= 1'b0;
                    if (!ext_ack)
                        cpu_state <= MEM_IDLE;
                end

                default: cpu_state <= MEM_IDLE;
            endcase
        end
    end

    // CPU SRAM control — combinational from FSM
    always @(*) begin
        cpu_sram_ce = 1'b0;
        cpu_sram_we = 1'b0;

        case (cpu_state)
            MEM_IDLE: begin
                if (cpu_start_internal) begin
                    cpu_sram_ce = 1'b1;
                    cpu_sram_we = cpu_wen && !cpu_is_subword;
                end
            end
            MEM_CPU_RMW: begin
                // Write back merged data
                cpu_sram_ce = 1'b1;
                cpu_sram_we = 1'b1;
            end
            default: ;
        endcase
    end

endmodule
