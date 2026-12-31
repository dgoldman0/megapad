// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_soc.v — Megapad-64 System-on-Chip Integration
// ============================================================================
//
// Wires together all major design modules:
//
//   CPU cores (×4)  ─┐
//   I-caches  (×4)  ─┤
//   Clusters  (×3)  ─┼─→  Bus arbiter  ─┬─→  Memory subsystem ─→ Ext-mem
//                     │                  └─→  MMIO decoder
//                     │
//   BIOS image ──────→ (platform-provisioned into Bank 0 at address 0)
//
// MMIO peripherals:  UART, Timer, Disk (SD), Mailbox, NIC,
//                    AES, SHA-3, WOTS, CRC, TRNG, Field ALU, NTT, KEM
//
// Tile engines: one private engine per full core and one per microcluster
//
// Conventions:
//   - Cores use active-high `rst`; peripherals use active-low `rst_n`.
//   - Bus arbiter presents flat-packed N_PORTS master ports.
//   - MMIO decoder fans 12-bit addresses to peripheral selects.
//
// Coding standard: Verilog-2001, no vendor primitives.
//

`include "mp64_pkg.vh"

module mp64_soc #(
    parameter CLOCK_HZ          = 100_000_000,
    parameter NUM_CORES         = 4,
    parameter NUM_CLUSTERS      = 3,
    parameter CORES_PER_CLUSTER = 4,
    parameter MEM_DEPTH         = 16384,    // per-bank depth (×512-bit rows)
    parameter EXT_MEM_SIZE_PARAM = 0,         // ext bytes; 0 = up to VRAM_BASE
    parameter [31:0] DISK_TOTAL_SECTORS = 32'd65536,
    // The settings, system and user cards' logical media windows, in
    // 512-byte sectors.
    parameter [31:0] SETTINGS_TOTAL_SECTORS = 32'd2048,
    parameter [31:0] SYSTEM_TOTAL_SECTORS = 32'd65536,
    parameter [31:0] USER_TOTAL_SECTORS = 32'd65536,
    // Chiplet ports built on this die, and the lent ranges each one holds.
    // Port vectors keep one element when no port is built; it is unused then.
    parameter NUM_CHIPLET_PORTS = 1,
    parameter CHIPLET_RANGES    = 8,
    // Each port's window into memory its chiplet lends is 2^W bytes.
    parameter CHIPLET_WINDOW_BITS = 48,
    parameter CP_W = (NUM_CHIPLET_PORTS > 0) ? NUM_CHIPLET_PORTS : 1
)(
    input  wire        sys_clk,
    input  wire        sys_rst_n,

    // === UART ===
    input  wire        uart_rxd,
    output wire        uart_txd,

    // === External Memory PHY ===
    output wire        phy_req,
    output wire [63:0] phy_addr,
    output wire        phy_wen,
    output wire [63:0] phy_wdata,
    output wire [7:0]  phy_burst_len,
    output wire        phy_cancel,
    input  wire [63:0] phy_rdata,
    input  wire        phy_rvalid,
    input  wire        phy_ready,
    input  wire        phy_error,
    input  wire        phy_cancel_done,

    // === SD card (SPI): the boot disk ===
    output wire        sd_sck,
    output wire        sd_mosi,
    input  wire        sd_miso,
    output wire        sd_cs_n,
    input  wire        sd_card_present,
    input  wire        sd_write_protected,

    // === Settings SD card (SPI): the settings disk ===
    // The slot's card is the settings disk, which the machine reads and never
    // writes: while a card is present the controller sees it write-protected.
    output wire        sd1_sck,
    output wire        sd1_mosi,
    input  wire        sd1_miso,
    output wire        sd1_cs_n,
    input  wire        sd1_card_present,

    // === System SD card (SPI): the system disk ===
    // As the settings slot: the machine reads this card and never writes it.
    output wire        sd2_sck,
    output wire        sd2_mosi,
    input  wire        sd2_miso,
    output wire        sd2_cs_n,
    input  wire        sd2_card_present,

    // === User SD card (SPI): the user disk ===
    // The machine reads and writes this card, as it does the boot disk's.
    output wire        sd3_sck,
    output wire        sd3_mosi,
    input  wire        sd3_miso,
    output wire        sd3_cs_n,
    input  wire        sd3_card_present,
    input  wire        sd3_write_protected,

    // === NIC PHY ===
    output wire        nic_tx_valid,
    output wire [7:0]  nic_tx_data,
    input  wire        nic_tx_ready,
    input  wire        nic_rx_valid,
    input  wire [7:0]  nic_rx_data,
    output wire        nic_rx_ready,
    input  wire        nic_link_up,

    // === Chiplet links, one per port (docs/chiplet-link.md) ===
    // Memory request channel (chiplet -> MegaPad) and its response
    input  wire [CP_W-1:0]    cl_rq_valid,
    output wire [CP_W-1:0]    cl_rq_ready,
    input  wire [CP_W*64-1:0] cl_rq_addr,
    input  wire [CP_W*64-1:0] cl_rq_wdata,
    input  wire [CP_W-1:0]    cl_rq_wen,
    input  wire [CP_W*2-1:0]  cl_rq_size,
    input  wire [CP_W*8-1:0]  cl_rq_len,
    input  wire [CP_W-1:0]    cl_rq_cancel,
    output wire [CP_W-1:0]    cl_rs_valid,
    input  wire [CP_W-1:0]    cl_rs_ready,
    output wire [CP_W*64-1:0] cl_rs_rdata,
    output wire [CP_W*2-1:0]  cl_rs_code,
    output wire [CP_W-1:0]    cl_rs_last,
    // Doorbell to the chiplet, and from it
    output wire [CP_W-1:0]    cl_dbt_valid,
    input  wire [CP_W-1:0]    cl_dbt_ready,
    output wire [CP_W*8-1:0]  cl_dbt_src,
    input  wire [CP_W-1:0]    cl_dbr_valid,
    output wire [CP_W-1:0]    cl_dbr_ready,
    input  wire [CP_W*8-1:0]  cl_dbr_dst,
    // MegaPad's writes into memory the chiplet lends, and their answers
    output wire [CP_W-1:0]     cl_wq_valid,
    input  wire [CP_W-1:0]     cl_wq_ready,
    output wire [CP_W*64-1:0]  cl_wq_addr,
    output wire [CP_W*512-1:0] cl_wq_data,
    output wire [CP_W*8-1:0]   cl_wq_len,
    output wire [CP_W*8-1:0]   cl_wq_zeros,
    output wire [CP_W-1:0]     cl_wq_cancel,
    input  wire [CP_W-1:0]     cl_wa_valid,
    output wire [CP_W-1:0]     cl_wa_ready,
    input  wire [CP_W*2-1:0]   cl_wa_code,
    // Sideband
    input  wire [CP_W-1:0]    cl_sb_present,
    output wire [CP_W-1:0]    cl_sb_rst_n,
    output wire [CP_W-1:0]    cl_sb_stop_req,
    input  wire [CP_W-1:0]    cl_sb_stopped,
    input  wire [CP_W-1:0]    cl_sb_ready,
    output wire [CP_W-1:0]    cl_sb_id_req,
    output wire [CP_W*8-1:0]  cl_sb_id_index,
    input  wire [CP_W-1:0]    cl_sb_id_ack,
    input  wire [CP_W*64-1:0] cl_sb_id_data,
    output wire [CP_W*64-1:0] cl_sb_boot_addr,
    output wire [CP_W*64-1:0] cl_sb_boot_len,
    output wire [CP_W*64-1:0] cl_sb_boot_arg,

    // === Debug ===
    output wire [7:0]  debug_leds
);

    // ========================================================================
    // Derived constants
    // ========================================================================
    localparam NIC_BUS_PORT  = NUM_CORES + NUM_CLUSTERS;
    localparam DISK_BUS_PORT = NIC_BUS_PORT + 1;
    localparam WOTS_BUS_PORT = DISK_BUS_PORT + 1;
    localparam N_BUS_PORTS   = WOTS_BUS_PORT + 1;
    localparam PORT_BITS     = (N_BUS_PORTS <= 1) ? 1 :
                               $clog2(N_BUS_PORTS);
    localparam [N_BUS_PORTS-1:0] WOTS_FIXED_QOS_MASK =
        {1'b1, {(N_BUS_PORTS-1){1'b0}}};

    // The machine's storage units, in unit order: the boot disk, the settings
    // disk, the system disk and the user disk.  Each has a controller of the
    // one design and a card slot of its own.  DISK_UNIT_WINDOW gives address
    // bits 11:7 of each controller's 128-byte MMIO window: 0x200, 0x280,
    // 0xD00 and 0xD80.  A unit set in DISK_UNIT_PROTECTED sees its card
    // write-protected whenever one is present; the others report their
    // slots' write-protect switches.
    localparam integer DISK_UNITS = 4;
    localparam [DISK_UNITS*5-1:0] DISK_UNIT_WINDOW =
        {5'b11011, 5'b11010, 5'b00101, 5'b00100};
    localparam [DISK_UNITS-1:0] DISK_UNIT_PROTECTED = 4'b0110;
    localparam [DISK_UNITS*32-1:0] DISK_UNIT_SECTORS =
        {USER_TOTAL_SECTORS, SYSTEM_TOTAL_SECTORS,
         SETTINGS_TOTAL_SECTORS, DISK_TOTAL_SECTORS};
    // Checkpoint 3 qualifies reflected/raw CRC, SHA3 streaming, public raw
    // Keccak, and the checked WOTS controller independently.
    localparam [63:0] CRYPTO_CAPS = 64'h0000_0000_0000_000F;

    // System-wide reset (active-high for cores, active-low for peripherals)
    wire rst_h = ~sys_rst_n;

    // Named reset seams keep cancellation scope explicit even though the
    // current production top has no independent reset-controller inputs.
    // They synthesize inactive today and give focused verification (or a
    // future controller) one unambiguous place to drive paired full-core and
    // individual microcore reset domains.
    wire [NUM_CORES-1:0] core_domain_reset;
    wire [NUM_CLUSTERS*CORES_PER_CLUSTER-1:0] cluster_micro_reset;
    assign core_domain_reset = {NUM_CORES{1'b0}};
    assign cluster_micro_reset =
        {(NUM_CLUSTERS*CORES_PER_CLUSTER){1'b0}};

    // ========================================================================
    // BIOS image  (build-sized prefix of Bank 0, mapped at address zero)
    // ========================================================================
    // This SoC module has no separate BIOS ROM and does not initialize Bank 0.
    // Simulation loaders and any eventual deployable board flow must provision
    // the build-sized image explicitly.  The standalone mp64_bios_rom target in
    // fpga/synth_yosys_all.tcl is a contents/resource check, not a boot path.

    // ========================================================================
    // CPU Cores + I-Caches
    // ========================================================================
    // Each core has:
    //   - I-cache (fetch path, refills via bus)
    //   - Data bus port (load/store → bus arbiter)
    //   - CSR/MEX ports to a private tile engine

    // Per-core wires
    wire [63:0] core_bus_addr  [0:NUM_CORES-1];
    wire [63:0] core_bus_wdata [0:NUM_CORES-1];
    wire [1:0]  core_bus_size  [0:NUM_CORES-1];
    wire        core_bus_valid [0:NUM_CORES-1];
    wire        core_bus_wen   [0:NUM_CORES-1];
    wire        core_bus_port_io [0:NUM_CORES-1];
    wire [63:0] core_bus_rdata [0:NUM_CORES-1];
    wire        core_bus_ready [0:NUM_CORES-1];
    wire        core_bus_error [0:NUM_CORES-1];

    // I-cache → bus (refill path)
    wire [63:0] ic_bus_addr    [0:NUM_CORES-1];
    wire        ic_bus_valid   [0:NUM_CORES-1];
    wire        ic_bus_wen     [0:NUM_CORES-1];
    wire [1:0]  ic_bus_size    [0:NUM_CORES-1];
    wire [63:0] ic_bus_rdata   [0:NUM_CORES-1];
    wire        ic_bus_ready   [0:NUM_CORES-1];
    wire        ic_bus_error   [0:NUM_CORES-1];
    wire [63:0] ic_bus_error_addr[0:NUM_CORES-1];

    // CPU ↔ I-cache
    wire [63:0] cpu_icache_addr    [0:NUM_CORES-1];
    wire        cpu_icache_req     [0:NUM_CORES-1];
    wire [63:0] cpu_icache_data    [0:NUM_CORES-1];
    wire        cpu_icache_hit     [0:NUM_CORES-1];
    wire        cpu_icache_stall   [0:NUM_CORES-1];
    wire        cpu_icache_enabled [0:NUM_CORES-1];
    wire        cpu_icache_inv_all [0:NUM_CORES-1];
    wire        cpu_icache_inv_line[0:NUM_CORES-1];
    wire [63:0] cpu_icache_inv_addr[0:NUM_CORES-1];
    wire [6:0]  cpu_icache_inv_size[0:NUM_CORES-1];
    wire        icache_inv_all     [0:NUM_CORES-1];
    wire        icache_inv_line    [0:NUM_CORES-1];
    wire [63:0] icache_inv_addr    [0:NUM_CORES-1];
    wire [6:0]  icache_inv_size    [0:NUM_CORES-1];
    wire [63:0] ic_stat_hits       [0:NUM_CORES-1];
    wire [63:0] ic_stat_misses     [0:NUM_CORES-1];

    // Every full core has a paired private tile writer.  Completed 64-byte
    // stores join only that core's CPU data-port invalidation stream.
    wire        core_tile_icache_inv_line[0:NUM_CORES-1];
    wire [63:0] core_tile_icache_inv_addr[0:NUM_CORES-1];

    // Per-core CSR/MEX path to the paired private tile engine.
    wire        core_csr_wen   [0:NUM_CORES-1];
    wire [7:0]  core_csr_addr  [0:NUM_CORES-1];
    wire [63:0] core_csr_wdata [0:NUM_CORES-1];
    wire [63:0] core_csr_rdata [0:NUM_CORES-1];
    wire [255:0] core_legacy_acc_state[0:NUM_CORES-1];
    wire [3:0]   core_legacy_acc_wen  [0:NUM_CORES-1];
    wire [255:0] core_legacy_acc_wdata[0:NUM_CORES-1];
    wire         core_acc_zero_consumed[0:NUM_CORES-1];

    wire        core_mex_valid     [0:NUM_CORES-1];
    wire [1:0]  core_mex_ss        [0:NUM_CORES-1];
    wire [1:0]  core_mex_op        [0:NUM_CORES-1];
    wire [2:0]  core_mex_funct     [0:NUM_CORES-1];
    wire [7:0]  core_mex_funct_byte[0:NUM_CORES-1];
    wire [63:0] core_mex_gpr_val   [0:NUM_CORES-1];
    wire [7:0]  core_mex_imm8      [0:NUM_CORES-1];
    wire [3:0]  core_mex_ext_mod   [0:NUM_CORES-1];
    wire        core_mex_ext_active[0:NUM_CORES-1];
    wire        core_mex_done      [0:NUM_CORES-1];
    wire        core_mex_zero_valid[0:NUM_CORES-1];
    wire        core_mex_zero      [0:NUM_CORES-1];
    wire        core_mex_busy      [0:NUM_CORES-1];
    wire [2:0]  core_mex_fault     [0:NUM_CORES-1];
    wire [63:0] core_mex_fault_addr[0:NUM_CORES-1];
    wire        core_mex_stall_cycle[0:NUM_CORES-1];
    wire        core_tacc_xfer_stall_cycle[0:NUM_CORES-1];
    wire        core_perf_extmem_word[0:NUM_CORES-1];
    wire [TACC_CALLER_BITS-1:0]
                 core_tile_caller_id[0:NUM_CORES-1];
    wire        core_tile_priv     [0:NUM_CORES-1];
    wire [63:0] core_tile_mpu_base [0:NUM_CORES-1];
    wire [63:0] core_tile_mpu_limit[0:NUM_CORES-1];
    wire        core_tile_mpu_enabled[0:NUM_CORES-1];
    wire        core_tile_allow_cluster_spad[0:NUM_CORES-1];
    wire [63:0] core_tacc_status   [0:NUM_CORES-1];
    wire        core_tacc_ctl_valid[0:NUM_CORES-1];
    wire [63:0] core_tacc_ctl_wdata[0:NUM_CORES-1];
    wire        core_tacc_ctl_done [0:NUM_CORES-1];
    wire [2:0]  core_tacc_ctl_fault[0:NUM_CORES-1];

    wire [63:0] core_tacc_status_raw[0:NUM_CORES-1];
    wire [TACC_EPOCH_BITS-1:0]
                 core_tile_engine_epoch[0:NUM_CORES-1];

    // Interrupts
    wire        irq_uart_w;
    wire        irq_nic_w;
    wire        irq_timer_w;
    // One line per core, the full cores first and then the small cores of
    // each cluster, in the order of their IDs.
    wire [NUM_CORES + NUM_CLUSTERS*CORES_PER_CLUSTER - 1:0] ipi_out;
    // A chiplet's doorbell is pending for the core.
    wire [NUM_CORES + NUM_CLUSTERS*CORES_PER_CLUSTER - 1:0] mbox_ef;
    wire [NUM_CORES*64-1:0] mbox_csr_rdata;  // each core's pending mask
    // RTC uptime, which every full core compares with its WAKE_MS
    wire [63:0] rtc_uptime_w;

    // NIC byte-DMA master.  It participates in the same memory arbiter as
    // CPUs and clusters so BIOS NET-RECV/NET-SEND reach real system RAM.
    wire        nic_dma_req;
    wire [63:0] nic_dma_addr;
    wire [7:0]  nic_dma_wdata;
    wire        nic_dma_wen;
    wire [7:0]  nic_dma_rdata;
    wire        nic_dma_ack;

    // Disk byte-DMA master uses an independent arbiter port.  Unlike sharing
    // a request mux with NIC, this preserves each device's held-request/ACK
    // ownership when both engines are active.  The storage units'
    // controllers share that port through mp64_byte_dma_arbiter, which holds
    // each beat's grant until it completes.  Unit U's tuple is bit U of the
    // request and write-enable vectors and its slice of the address and
    // data vectors.
    wire [DISK_UNITS-1:0]    disk_unit_dma_req;
    wire [DISK_UNITS*64-1:0] disk_unit_dma_addr;
    wire [DISK_UNITS*8-1:0]  disk_unit_dma_wdata;
    wire [DISK_UNITS-1:0]    disk_unit_dma_wen;
    wire [7:0]               disk_unit_dma_rdata;
    wire [DISK_UNITS-1:0]    disk_unit_dma_ack;
    wire [DISK_UNITS-1:0]    disk_unit_dma_err;
    wire        disk_dma_req;
    wire [63:0] disk_dma_addr;
    wire [7:0]  disk_dma_wdata;
    wire        disk_dma_wen;
    wire [7:0]  disk_dma_rdata;
    wire        disk_dma_ack;
    wire        disk_dma_err;

    // ---- SysInfo localparams (match emulator devices.py register map) ----
    localparam [63:0] MEM_SIZE_BYTES  = MEM_DEPTH * 512 / 8 * 4;  // 4 banks total
    localparam [63:0] BANK0_SIZE      = MEM_DEPTH * 512 / 8;      // 1 bank (system RAM)
    localparam integer NUM_GLOBAL_CORES =
        NUM_CORES + NUM_CLUSTERS * CORES_PER_CLUSTER;
    localparam [63:0] NUM_ALL_CORES   = NUM_GLOBAL_CORES;
    // Chiplet ports take the IDs that follow the cores'.
    localparam [MP64_CORE_ID_BITS-1:0] CHIPLET_ID_BASE = NUM_GLOBAL_CORES;
    localparam [63:0] HBW_SIZE_BYTES  = 3 * BANK0_SIZE;           // 3 HBW banks
    localparam [31:0] EXT_MEM_BASE    = MP64_EXT_MEM_BASE;
    // The external allocation window ends where the distinct VRAM window
    // begins.  Clamp an oversized board parameter rather than allowing one
    // DMA request to straddle external RAM and VRAM as if they were one span.
    localparam [63:0] EXT_MEM_REQUESTED_SIZE = (EXT_MEM_SIZE_PARAM != 0)
                                        ? EXT_MEM_SIZE_PARAM
                                        : (MP64_VRAM_BASE_ADDR - EXT_MEM_BASE);
    localparam [63:0] EXT_MEM_MAX_SIZE = MP64_VRAM_BASE_ADDR - EXT_MEM_BASE;
    localparam [63:0] EXT_MEM_SIZE = (EXT_MEM_REQUESTED_SIZE < EXT_MEM_MAX_SIZE)
                                        ? EXT_MEM_REQUESTED_SIZE
                                        : EXT_MEM_MAX_SIZE;
    localparam [63:0] EXT_MEM_LIMIT = {32'd0, EXT_MEM_BASE} + EXT_MEM_SIZE;
    localparam [63:0] VRAM_LIMIT = {32'd0, MP64_VRAM_BASE_ADDR} +
                                    {32'd0, MP64_VRAM_DEFAULT_SIZE};
    localparam [63:0] HBW_LIMIT = {32'd0, MP64_HBW_BASE_ADDR} + HBW_SIZE_BYTES;
    reg [63:0] sysinfo_cluster_en;  // R/W at SysInfo offset 0x18

    genvar ci;
    generate
        for (ci = 0; ci < NUM_CORES; ci = ci + 1) begin : g_core

            mp64_cpu #(
                .CORE_ID_W (MP64_CORE_ID_BITS)
            ) u_cpu (
                .clk             (sys_clk),
                .rst             (rst_h | core_domain_reset[ci]),
                .core_id         (ci[MP64_CORE_ID_BITS-1:0]),

                // I-cache interface
                .icache_addr     (cpu_icache_addr[ci]),
                .icache_req      (cpu_icache_req[ci]),
                .icache_data     (cpu_icache_data[ci]),
                .icache_hit      (cpu_icache_hit[ci]),
                .icache_stall    (cpu_icache_stall[ci]),
                .icache_error    (ic_bus_error[ci]),
                .icache_error_addr(ic_bus_error_addr[ci]),
                .icache_enabled  (cpu_icache_enabled[ci]),
                .icache_inv_all  (cpu_icache_inv_all[ci]),
                .icache_inv_line (cpu_icache_inv_line[ci]),
                .icache_inv_addr (cpu_icache_inv_addr[ci]),
                .icache_inv_size (cpu_icache_inv_size[ci]),
                .icache_stat_hits  (ic_stat_hits[ci]),
                .icache_stat_misses(ic_stat_misses[ci]),

                // Data bus
                .bus_valid       (core_bus_valid[ci]),
                .bus_addr        (core_bus_addr[ci]),
                .bus_wdata       (core_bus_wdata[ci]),
                .bus_wen         (core_bus_wen[ci]),
                .bus_size        (core_bus_size[ci]),
                .bus_port_io     (core_bus_port_io[ci]),
                .bus_rdata       (core_bus_rdata[ci]),
                .bus_ready       (core_bus_ready[ci]),
                .bus_error       (core_bus_error[ci]),

                // CSR / MEX (tile engine)
                .csr_wen         (core_csr_wen[ci]),
                .csr_addr        (core_csr_addr[ci]),
                .csr_wdata       (core_csr_wdata[ci]),
                .csr_rdata       (core_csr_rdata[ci]),
                .legacy_acc_state(core_legacy_acc_state[ci]),
                .legacy_acc_wen  (core_legacy_acc_wen[ci]),
                .legacy_acc_wdata(core_legacy_acc_wdata[ci]),
                .mex_valid       (core_mex_valid[ci]),
                .mex_ss          (core_mex_ss[ci]),
                .mex_op          (core_mex_op[ci]),
                .mex_funct       (core_mex_funct[ci]),
                .mex_funct_byte  (core_mex_funct_byte[ci]),
                .mex_gpr_val     (core_mex_gpr_val[ci]),
                .mex_imm8        (core_mex_imm8[ci]),
                .mex_ext_mod     (core_mex_ext_mod[ci]),
                .mex_ext_active  (core_mex_ext_active[ci]),
                .mex_done        (core_mex_done[ci]),
                .mex_zero_valid  (core_mex_zero_valid[ci]),
                .mex_zero        (core_mex_zero[ci]),
                .mex_busy        (core_mex_busy[ci]),
                .mex_fault       (core_mex_fault[ci]),
                .mex_fault_addr  (core_mex_fault_addr[ci]),
                .mex_stall_cycle (
                    core_mex_stall_cycle[ci] ||
                    core_tacc_xfer_stall_cycle[ci]),
                .perf_extmem_word(core_perf_extmem_word[ci]),
                .tile_caller_id  (core_tile_caller_id[ci]),
                .tile_priv       (core_tile_priv[ci]),
                .tile_mpu_base   (core_tile_mpu_base[ci]),
                .tile_mpu_limit  (core_tile_mpu_limit[ci]),
                .tile_mpu_enabled(core_tile_mpu_enabled[ci]),
                .tile_allow_cluster_spad(
                    core_tile_allow_cluster_spad[ci]),
                .tacc_status     (core_tacc_status[ci]),
                .tacc_ctl_valid  (core_tacc_ctl_valid[ci]),
                .tacc_ctl_wdata  (core_tacc_ctl_wdata[ci]),
                .tacc_ctl_done   (core_tacc_ctl_done[ci]),
                .tacc_ctl_fault  (core_tacc_ctl_fault[ci]),

                // Interrupts.  UART and NIC requests reach core 0 only.
                .irq_timer       (irq_timer_w),
                .irq_uart        (ci == 0 ? irq_uart_w : 1'b0),
                .irq_nic         (ci == 0 ? irq_nic_w : 1'b0),
                .irq_ipi         (ipi_out[ci]),
                .ipi_pending     (mbox_csr_rdata[ci*64 +: 64]),
                .rtc_uptime_ms   (rtc_uptime_w),

                // Info
                .mem_size_bytes  (MEM_SIZE_BYTES),
                // External flag 0: a chiplet has signalled this core.
                .ef_flags        ({3'b000, mbox_ef[ci]})
            );

            // MEX execution keeps the CPU data port quiescent until the
            // paired tile engine's final ACK.  If that invariant is ever
            // broken, use the cache's oversize fail-safe to flush without
            // resetting statistics rather than dropping either write.
            wire inv_collision = cpu_icache_inv_line[ci]
                               && core_tile_icache_inv_line[ci];
            assign icache_inv_all[ci] = cpu_icache_inv_all[ci];
            assign icache_inv_line[ci] = cpu_icache_inv_line[ci]
                                       || core_tile_icache_inv_line[ci];
            assign icache_inv_addr[ci] = core_tile_icache_inv_line[ci]
                                       ? core_tile_icache_inv_addr[ci]
                                       : cpu_icache_inv_addr[ci];
            assign icache_inv_size[ci] = inv_collision
                                       ? 7'd65
                                       : core_tile_icache_inv_line[ci]
                                       ? 7'd64
                                       : cpu_icache_inv_size[ci];

            mp64_icache u_icache (
                .clk         (sys_clk),
                .rst         (rst_h | core_domain_reset[ci]),

                // CPU fetch side
                .enabled     (cpu_icache_enabled[ci]),
                .fetch_addr  (cpu_icache_addr[ci]),
                .fetch_valid (cpu_icache_req[ci]),
                .fetch_data  (cpu_icache_data[ci]),
                .fetch_hit   (cpu_icache_hit[ci]),
                .fetch_stall (cpu_icache_stall[ci]),

                // Bus refill side
                .bus_valid   (ic_bus_valid[ci]),
                .bus_addr    (ic_bus_addr[ci]),
                .bus_rdata   (ic_bus_rdata[ci]),
                .bus_ready   (ic_bus_ready[ci]),
                .bus_error   (ic_bus_error[ci]),
                .bus_wen     (ic_bus_wen[ci]),
                .bus_size    (ic_bus_size[ci]),

                // Invalidation
                .inv_all     (icache_inv_all[ci]),
                .inv_line    (icache_inv_line[ci]),
                .inv_addr    (icache_inv_addr[ci]),
                .inv_size    (icache_inv_size[ci]),

                // Stats
                .stat_hits   (ic_stat_hits[ci]),
                .stat_misses (ic_stat_misses[ci])
            );

`ifndef SYNTHESIS
            always @(posedge sys_clk) begin
                if (!rst_h && cpu_icache_inv_line[ci]
                           && core_tile_icache_inv_line[ci])
                    $error("core %0d CPU and tile writes completed in the same cycle",
                           ci);
            end
`endif

        end // g_core
    endgenerate

    // ========================================================================
    // Micro-Core Clusters
    // ========================================================================
    wire        cluster_bus_valid [0:NUM_CLUSTERS-1];
    wire [63:0] cluster_bus_addr  [0:NUM_CLUSTERS-1];
    wire [63:0] cluster_bus_wdata [0:NUM_CLUSTERS-1];
    wire        cluster_bus_wen   [0:NUM_CLUSTERS-1];
    wire [1:0]  cluster_bus_size  [0:NUM_CLUSTERS-1];
    wire        cluster_bus_requester_valid[0:NUM_CLUSTERS-1];
    wire [MP64_CORE_ID_BITS-1:0]
                cluster_bus_requester_id[0:NUM_CLUSTERS-1];
    wire [63:0] cluster_bus_rdata [0:NUM_CLUSTERS-1];
    wire        cluster_bus_ready [0:NUM_CLUSTERS-1];
    wire        cluster_bus_error [0:NUM_CLUSTERS-1];

    // Per-cluster tile memory ports (from shared tile engines)
    wire        cluster_tile_req    [0:NUM_CLUSTERS-1];
    wire [31:0] cluster_tile_addr   [0:NUM_CLUSTERS-1];
    wire        cluster_tile_wen    [0:NUM_CLUSTERS-1];
    wire [511:0]cluster_tile_wdata  [0:NUM_CLUSTERS-1];
    wire [511:0]cluster_tile_rdata  [0:NUM_CLUSTERS-1];
    wire        cluster_tile_ack    [0:NUM_CLUSTERS-1];
    wire        cluster_tile_error  [0:NUM_CLUSTERS-1];
    wire [63:0] cluster_tile_fault_addr[0:NUM_CLUSTERS-1];

    // Per-cluster ext tile memory ports
    wire        cluster_ext_tile_req   [0:NUM_CLUSTERS-1];
    wire [63:0] cluster_ext_tile_addr  [0:NUM_CLUSTERS-1];
    wire        cluster_ext_tile_wen   [0:NUM_CLUSTERS-1];
    wire [511:0]cluster_ext_tile_wdata [0:NUM_CLUSTERS-1];
    wire [511:0]cluster_ext_tile_rdata [0:NUM_CLUSTERS-1];
    wire        cluster_ext_tile_ack   [0:NUM_CLUSTERS-1];
    wire        cluster_ext_tile_error [0:NUM_CLUSTERS-1];
    wire [63:0] cluster_ext_tile_fault_addr[0:NUM_CLUSTERS-1];
    wire        cluster_tile_source_cancel[0:NUM_CLUSTERS-1];

    wire         cluster_tacc_xfer_req [0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_store[0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_ext [0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_link[0:NUM_CLUSTERS-1];
    wire [7:0]   cluster_tacc_xfer_port[0:NUM_CLUSTERS-1];
    wire [63:0]  cluster_tacc_xfer_base[0:NUM_CLUSTERS-1];
    wire [3:0]   cluster_tacc_xfer_format_ew[0:NUM_CLUSTERS-1];
    wire [7:0]   cluster_tacc_xfer_token[0:NUM_CLUSTERS-1];
    wire [2047:0] cluster_tacc_xfer_store_image[0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_cancel[0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_finish[0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_done[0:NUM_CLUSTERS-1];
    wire [7:0]   cluster_tacc_xfer_response_token[0:NUM_CLUSTERS-1];
    wire [2:0]   cluster_tacc_xfer_fault[0:NUM_CLUSTERS-1];
    wire [63:0]  cluster_tacc_xfer_fault_addr[0:NUM_CLUSTERS-1];
    wire [2047:0] cluster_tacc_xfer_load_image[0:NUM_CLUSTERS-1];
    wire         cluster_tacc_xfer_stall_cycle[0:NUM_CLUSTERS-1];

    genvar ki;
    genvar kc;
    generate
        for (ki = 0; ki < NUM_CLUSTERS; ki = ki + 1) begin : g_cluster
            // The mailbox's flag line of each small core is its flag 0.
            wire [CORES_PER_CLUSTER*4-1:0] cluster_ef;
            for (kc = 0; kc < CORES_PER_CLUSTER; kc = kc + 1) begin : g_ef
                assign cluster_ef[kc*4 +: 4] =
                    {3'b000,
                     mbox_ef[NUM_CORES + ki*CORES_PER_CLUSTER + kc]};
            end
            mp64_cluster #(
                .N             (CORES_PER_CLUSTER),
                .CLUSTER_ID_BASE(NUM_CORES[7:0] +
                                 ki[7:0] * CORES_PER_CLUSTER[7:0]),
                .TACC_BANK0_LIMIT(BANK0_SIZE),
                .TACC_EXT_LIMIT  (EXT_MEM_LIMIT),
                .TACC_VRAM_BASE  ({32'd0, MP64_VRAM_BASE_ADDR}),
                .TACC_VRAM_LIMIT (VRAM_LIMIT),
                .TACC_HBW_LIMIT  (HBW_LIMIT),
                .TACC_WINDOW_BASE (MP64_CHIPLET_WINDOW_BASE),
                .TACC_WINDOW_BITS (CHIPLET_WINDOW_BITS),
                .TACC_WINDOW_PORTS(NUM_CHIPLET_PORTS)
            ) u_cluster (
                .clk         (sys_clk),
                .rst         (rst_h),
                .cluster_en  (sysinfo_cluster_en[ki]),
                .tile_engine_reset(1'b0),
                .micro_reset (cluster_micro_reset[
                    ki*CORES_PER_CLUSTER +: CORES_PER_CLUSTER]),

                .bus_valid   (cluster_bus_valid[ki]),
                .bus_addr    (cluster_bus_addr[ki]),
                .bus_wdata   (cluster_bus_wdata[ki]),
                .bus_wen     (cluster_bus_wen[ki]),
                .bus_size    (cluster_bus_size[ki]),
                .bus_requester_valid(
                    cluster_bus_requester_valid[ki]),
                .bus_requester_id(cluster_bus_requester_id[ki]),
                .bus_rdata   (cluster_bus_rdata[ki]),
                .bus_ready   (cluster_bus_ready[ki]),
                .bus_error   (cluster_bus_error[ki]),

                .irq_timer   ({CORES_PER_CLUSTER{irq_timer_w}}),
                .irq_ipi     (ipi_out[NUM_CORES + ki*CORES_PER_CLUSTER
                                      +: CORES_PER_CLUSTER]),
                .ef_flags    (cluster_ef),

                // Tile memory ports
                .tile_req    (cluster_tile_req[ki]),
                .tile_addr   (cluster_tile_addr[ki]),
                .tile_wen    (cluster_tile_wen[ki]),
                .tile_wdata  (cluster_tile_wdata[ki]),
                .tile_rdata  (cluster_tile_rdata[ki]),
                .tile_ack    (cluster_tile_ack[ki]),
                .tile_error  (cluster_tile_error[ki]),
                .tile_fault_addr(cluster_tile_fault_addr[ki]),

                .ext_tile_req  (cluster_ext_tile_req[ki]),
                .ext_tile_addr (cluster_ext_tile_addr[ki]),
                .ext_tile_wen  (cluster_ext_tile_wen[ki]),
                .ext_tile_wdata(cluster_ext_tile_wdata[ki]),
                .ext_tile_rdata(cluster_ext_tile_rdata[ki]),
                .ext_tile_ack  (cluster_ext_tile_ack[ki]),
                .ext_tile_error(cluster_ext_tile_error[ki]),
                .ext_tile_fault_addr(
                    cluster_ext_tile_fault_addr[ki]),
                .tile_source_cancel(
                    cluster_tile_source_cancel[ki]),

                .tacc_xfer_req (cluster_tacc_xfer_req[ki]),
                .tacc_xfer_store(cluster_tacc_xfer_store[ki]),
                .tacc_xfer_ext (cluster_tacc_xfer_ext[ki]),
                .tacc_xfer_link(cluster_tacc_xfer_link[ki]),
                .tacc_xfer_port(cluster_tacc_xfer_port[ki]),
                .tacc_xfer_base(cluster_tacc_xfer_base[ki]),
                .tacc_xfer_format_ew(
                    cluster_tacc_xfer_format_ew[ki]),
                .tacc_xfer_token(cluster_tacc_xfer_token[ki]),
                .tacc_xfer_store_image(
                    cluster_tacc_xfer_store_image[ki]),
                .tacc_xfer_cancel(cluster_tacc_xfer_cancel[ki]),
                .tacc_xfer_finish(cluster_tacc_xfer_finish[ki]),
                .tacc_xfer_done(cluster_tacc_xfer_done[ki]),
                .tacc_xfer_response_token(
                    cluster_tacc_xfer_response_token[ki]),
                .tacc_xfer_fault(cluster_tacc_xfer_fault[ki]),
                .tacc_xfer_fault_addr(
                    cluster_tacc_xfer_fault_addr[ki]),
                .tacc_xfer_load_image(
                    cluster_tacc_xfer_load_image[ki]),
                .tacc_xfer_stall_cycle(
                    cluster_tacc_xfer_stall_cycle[ki])
            );
        end
    endgenerate

    // ========================================================================
    // Bus Arbiter — pack N_BUS_PORTS flat signals
    // ========================================================================
    // Port layout: [0..NUM_CORES-1] = muxed CPU data/I-cache buses
    //              [NUM_CORES..NIC_BUS_PORT-1] = cluster buses
    //              [NIC_BUS_PORT] = NIC byte-DMA master
    //              [DISK_BUS_PORT] = disk byte-DMA master
    //              [WOTS_BUS_PORT] = WOTS read-only byte-DMA master
    //
    // Each full core's I-cache refill shares its data requester because the
    // core stalls during refill; those two sources are time-multiplexed below.
    // The reusable mp64_bus default is only four ports, so this top passes the
    // complete derived core/cluster/NIC/disk/WOTS count explicitly.

    // Per-core muxed bus signals (icache has priority when it's refilling)
    wire [63:0] muxed_addr  [0:NUM_CORES-1];
    wire [63:0] muxed_wdata [0:NUM_CORES-1];
    wire [1:0]  muxed_size  [0:NUM_CORES-1];
    wire        muxed_valid [0:NUM_CORES-1];
    wire        muxed_wen   [0:NUM_CORES-1];
    wire        muxed_port_io [0:NUM_CORES-1];

    genvar mi;
    generate
        for (mi = 0; mi < NUM_CORES; mi = mi + 1) begin : g_bus_mux
            wire bus_resp_ready;
            wire bus_resp_error;
            wire [63:0] bus_resp_rdata;

            mp64_core_bus_mux u_core_bus_mux (
                .clk          (sys_clk),
                .rst_n        (sys_rst_n),
                .core_valid   (core_bus_valid[mi]),
                .core_addr    (core_bus_addr[mi]),
                .core_wdata   (core_bus_wdata[mi]),
                .core_wen     (core_bus_wen[mi]),
                .core_size    (core_bus_size[mi]),
                .core_port_io (core_bus_port_io[mi]),
                .ic_valid     (ic_bus_valid[mi]),
                .ic_addr      (ic_bus_addr[mi]),
                .ic_wen       (ic_bus_wen[mi]),
                .ic_size      (ic_bus_size[mi]),
                .mux_valid    (muxed_valid[mi]),
                .mux_addr     (muxed_addr[mi]),
                .mux_wdata    (muxed_wdata[mi]),
                .mux_wen      (muxed_wen[mi]),
                .mux_size     (muxed_size[mi]),
                .mux_port_io  (muxed_port_io[mi]),
                .bus_rdata    (bus_resp_rdata),
                .bus_ready    (bus_resp_ready),
                .bus_error    (bus_resp_error),
                .core_rdata   (core_bus_rdata[mi]),
                .core_ready   (core_bus_ready[mi]),
                .core_error   (core_bus_error[mi]),
                .ic_rdata     (ic_bus_rdata[mi]),
                .ic_ready     (ic_bus_ready[mi]),
                .ic_error     (ic_bus_error[mi]),
                .ic_error_addr(ic_bus_error_addr[mi])
            );
        end
    endgenerate

    // Flat-pack all N_BUS_PORTS master signals for the bus arbiter
    wire [N_BUS_PORTS-1:0]    bus_cpu_valid;
    wire [N_BUS_PORTS*64-1:0] bus_cpu_addr;
    wire [N_BUS_PORTS*64-1:0] bus_cpu_wdata;
    wire [N_BUS_PORTS-1:0]    bus_cpu_wen;
    wire [N_BUS_PORTS*2-1:0]  bus_cpu_size;
    wire [N_BUS_PORTS-1:0]    bus_cpu_port_io;
    wire [N_BUS_PORTS-1:0]    bus_cpu_requester_valid;
    wire [N_BUS_PORTS*MP64_CORE_ID_BITS-1:0]
                              bus_cpu_requester_id;
    wire [N_BUS_PORTS*64-1:0] bus_cpu_rdata;
    wire [N_BUS_PORTS-1:0]    bus_cpu_ready;
    wire [N_BUS_PORTS-1:0]    bus_cpu_accept;
    wire [N_BUS_PORTS*2-1:0]  bus_cpu_resp_code;
    wire [N_BUS_PORTS-1:0]    bus_err_w;
    wire [63:0]               nic_dma_bus_rdata;
    wire [63:0]               disk_dma_bus_rdata;

    genvar pi;
    generate
        // Ports [0..NUM_CORES-1]: muxed CPU/I-cache
        for (pi = 0; pi < NUM_CORES; pi = pi + 1) begin : g_pack_core
            assign bus_cpu_valid[pi]           = muxed_valid[pi];
            assign bus_cpu_addr [pi*64 +: 64]  = muxed_addr[pi];
            assign bus_cpu_wdata[pi*64 +: 64]  = muxed_wdata[pi];
            assign bus_cpu_wen  [pi]           = muxed_wen[pi];
            assign bus_cpu_size [pi*2  +: 2]   = muxed_size[pi];
            assign bus_cpu_port_io[pi]         = muxed_port_io[pi];
            assign bus_cpu_requester_valid[pi] = 1'b1;
            assign bus_cpu_requester_id[
                pi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
                    pi[MP64_CORE_ID_BITS-1:0];
        end

        // Ports [NUM_CORES..NIC_BUS_PORT-1]: clusters
        for (pi = 0; pi < NUM_CLUSTERS; pi = pi + 1) begin : g_pack_cluster
            localparam P = NUM_CORES + pi;
            assign bus_cpu_valid[P]           = cluster_bus_valid[pi];
            assign bus_cpu_addr [P*64 +: 64]  = cluster_bus_addr[pi];
            assign bus_cpu_wdata[P*64 +: 64]  = cluster_bus_wdata[pi];
            assign bus_cpu_wen  [P]           = cluster_bus_wen[pi];
            assign bus_cpu_size [P*2  +: 2]   = cluster_bus_size[pi];
            assign bus_cpu_port_io[P]          = 1'b0;
            assign bus_cpu_requester_valid[P] =
                cluster_bus_requester_valid[pi];
            assign bus_cpu_requester_id[
                P*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
                    cluster_bus_requester_id[pi];
        end
    endgenerate

    // Pack the NIC as a normal byte-wide memory master.  mp64_memory expects
    // sub-word write data in the low bits and returns the containing 64-bit
    // word, so reads select the addressed byte lane on acknowledgement.
    assign bus_cpu_valid[NIC_BUS_PORT]                 = nic_dma_req;
    assign bus_cpu_addr [NIC_BUS_PORT*64 +: 64]        = nic_dma_addr;
    assign bus_cpu_wdata[NIC_BUS_PORT*64 +: 64]        = {56'd0, nic_dma_wdata};
    assign bus_cpu_wen  [NIC_BUS_PORT]                 = nic_dma_wen;
    assign bus_cpu_size [NIC_BUS_PORT*2 +: 2]          = BUS_BYTE;
    assign bus_cpu_port_io[NIC_BUS_PORT]               = 1'b0;
    assign bus_cpu_requester_valid[NIC_BUS_PORT]        = 1'b0;
    assign bus_cpu_requester_id[
        NIC_BUS_PORT*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
            {MP64_CORE_ID_BITS{1'b0}};
    assign nic_dma_bus_rdata = bus_cpu_rdata[NIC_BUS_PORT*64 +: 64];
    assign nic_dma_rdata = nic_dma_bus_rdata[nic_dma_addr[2:0]*8 +: 8];
    assign nic_dma_ack   = bus_cpu_ready[NIC_BUS_PORT];

    // Pack disk DMA identically: byte writes are presented in the low lane for
    // mp64_memory's RMW path, and reads select the addressed lane on response.
    assign bus_cpu_valid[DISK_BUS_PORT]                 = disk_dma_req;
    assign bus_cpu_addr [DISK_BUS_PORT*64 +: 64]        = disk_dma_addr;
    assign bus_cpu_wdata[DISK_BUS_PORT*64 +: 64]        = {56'd0, disk_dma_wdata};
    assign bus_cpu_wen  [DISK_BUS_PORT]                 = disk_dma_wen;
    assign bus_cpu_size [DISK_BUS_PORT*2 +: 2]          = BUS_BYTE;
    assign bus_cpu_port_io[DISK_BUS_PORT]               = 1'b0;
    assign bus_cpu_requester_valid[DISK_BUS_PORT]        = 1'b0;
    assign bus_cpu_requester_id[
        DISK_BUS_PORT*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
            {MP64_CORE_ID_BITS{1'b0}};
    assign disk_dma_bus_rdata = bus_cpu_rdata[DISK_BUS_PORT*64 +: 64];
    assign disk_dma_rdata = disk_dma_bus_rdata[disk_dma_addr[2:0]*8 +: 8];
    assign disk_dma_ack = bus_cpu_ready[DISK_BUS_PORT];
    assign disk_dma_err = bus_err_w[DISK_BUS_PORT];

    // The production WOTS controller is an ordinary read-only byte requester.
    // ACCEPT marks capture; READY and RESP_CODE are the later terminal beat.
    wire        wots_dma_valid;
    wire [63:0] wots_dma_addr;
    wire        wots_dma_accept;
    wire [63:0] wots_dma_rdata;
    wire        wots_dma_resp_valid;
    wire [1:0]  wots_dma_resp_code;
    assign bus_cpu_valid[WOTS_BUS_PORT]                 = wots_dma_valid;
    assign bus_cpu_addr [WOTS_BUS_PORT*64 +: 64]        = wots_dma_addr;
    assign bus_cpu_wdata[WOTS_BUS_PORT*64 +: 64]        = 64'd0;
    assign bus_cpu_wen  [WOTS_BUS_PORT]                 = 1'b0;
    assign bus_cpu_size [WOTS_BUS_PORT*2 +: 2]          = BUS_BYTE;
    assign bus_cpu_port_io[WOTS_BUS_PORT]               = 1'b0;
    assign bus_cpu_requester_valid[WOTS_BUS_PORT]       = 1'b0;
    assign bus_cpu_requester_id[
        WOTS_BUS_PORT*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
            {MP64_CORE_ID_BITS{1'b0}};
    assign wots_dma_accept = bus_cpu_accept[WOTS_BUS_PORT];
    assign wots_dma_rdata =
        bus_cpu_rdata[WOTS_BUS_PORT*64 +: 64];
    assign wots_dma_resp_valid = bus_cpu_ready[WOTS_BUS_PORT];
    assign wots_dma_resp_code =
        bus_cpu_resp_code[WOTS_BUS_PORT*2 +: 2];

    // Unpack bus responses back to cores and clusters
    generate
        for (pi = 0; pi < NUM_CORES; pi = pi + 1) begin : g_unpack_core
            // Route through the mux demux logic above
            assign g_bus_mux[pi].bus_resp_rdata = bus_cpu_rdata[pi*64 +: 64];
            assign g_bus_mux[pi].bus_resp_ready = bus_cpu_ready[pi];
            assign g_bus_mux[pi].bus_resp_error = bus_err_w[pi];
        end
        for (pi = 0; pi < NUM_CLUSTERS; pi = pi + 1) begin : g_unpack_cluster
            localparam P = NUM_CORES + pi;
            assign cluster_bus_rdata[pi] = bus_cpu_rdata[P*64 +: 64];
            assign cluster_bus_ready[pi] = bus_cpu_ready[P];
            assign cluster_bus_error[pi] = bus_err_w[P];
        end
    endgenerate

    // ---- Bus arbiter instance -----------------------------------------------
    wire        bus_mem_req;
    wire [63:0] bus_mem_addr;
    wire [63:0] bus_mem_wdata;
    wire        bus_mem_wen;
    wire [1:0]  bus_mem_size;
    wire [63:0] bus_mem_rdata;
    wire        bus_mem_ack;
    // The memory subsystem's answer to an address outside the memory map.
    wire        bus_mem_fault;

    wire        bus_mmio_req;
    wire [11:0] bus_mmio_addr;
    wire [63:0] bus_mmio_wdata;
    wire        bus_mmio_wen;
    wire [1:0]  bus_mmio_size;
    wire [63:0] bus_mmio_rdata;
    wire        bus_mmio_ack;

    wire        bus_mmio_port_io;
    wire        bus_mmio_requester_valid;
    wire [MP64_CORE_ID_BITS-1:0] bus_mmio_requester_id;

    mp64_bus #(
        .N_PORTS   (N_BUS_PORTS),
        .PORT_BITS (PORT_BITS),
        .REQUESTER_ID_BITS(MP64_CORE_ID_BITS),
        .FIXED_WEIGHT1_MASK(WOTS_FIXED_QOS_MASK)
    ) u_bus (
        .clk       (sys_clk),
        .rst_n     (sys_rst_n),

        .cpu_valid (bus_cpu_valid),
        .cpu_addr  (bus_cpu_addr),
        .cpu_wdata (bus_cpu_wdata),
        .cpu_wen   (bus_cpu_wen),
        .cpu_size  (bus_cpu_size),
        .cpu_port_io(bus_cpu_port_io),
        .cpu_requester_valid(bus_cpu_requester_valid),
        .cpu_requester_id(bus_cpu_requester_id),
        .cpu_rdata (bus_cpu_rdata),
        .cpu_ready (bus_cpu_ready),
        .cpu_accept(bus_cpu_accept),
        .cpu_resp_code(bus_cpu_resp_code),

        .mem_req   (bus_mem_req),
        .mem_addr  (bus_mem_addr),
        .mem_wdata (bus_mem_wdata),
        .mem_wen   (bus_mem_wen),
        .mem_size  (bus_mem_size),
        .mem_rdata (bus_mem_rdata),
        .mem_ack   (bus_mem_ack),
        // An address outside the memory map is a target fault, distinct
        // from a bus timeout.  External-memory errors still answer OK.
        .mem_resp_code(bus_mem_fault ? BUS_RESP_TARGET_FAULT : BUS_RESP_OK),

        .mmio_req   (bus_mmio_req),
        .mmio_addr  (bus_mmio_addr),
        .mmio_wdata (bus_mmio_wdata),
        .mmio_wen   (bus_mmio_wen),
        .mmio_size  (bus_mmio_size),
        .mmio_port_io(bus_mmio_port_io),
        .mmio_requester_valid(bus_mmio_requester_valid),
        .mmio_requester_id(bus_mmio_requester_id),
        .mmio_rdata (bus_mmio_rdata),
        .mmio_ack   (bus_mmio_ack),

        .qos_csr_wen   (1'b0),
        .qos_csr_addr  (8'd0),
        .qos_csr_wdata (64'd0),
        .qos_csr_rdata (),

        .bus_err    (bus_err_w)
    );

    // ========================================================================
    // Memory Subsystem
    // ========================================================================
    wire        tile_mem_req;
    wire [31:0] tile_mem_addr;
    wire        tile_mem_wen;
    wire [511:0]tile_mem_wdata;
    wire [511:0]tile_mem_rdata;
    wire        tile_mem_ack;
    wire        tile_mem_accept;
    wire        tile_mem_cancel;
    wire        tile_mem_error;
    wire [63:0] tile_mem_fault_addr;

    wire        mem_ext_req;
    wire [63:0] mem_ext_addr;
    wire [63:0] mem_ext_wdata;
    wire        mem_ext_wen;
    wire [1:0]  mem_ext_size;
    wire [63:0] mem_ext_rdata;
    wire        mem_ext_ack;

    mp64_memory #(
        .BANK_DEPTH (MEM_DEPTH),
        .EXT_BASE   ({32'd0, EXT_MEM_BASE}),
        .EXT_LIMIT  (EXT_MEM_LIMIT),
        .VRAM_BASE  ({32'd0, MP64_VRAM_BASE_ADDR}),
        .VRAM_LIMIT (VRAM_LIMIT)
    ) u_memory (
        .clk       (sys_clk),
        .rst_n     (sys_rst_n),

        // CPU port (from bus arbiter)
        .cpu_req   (bus_mem_req),
        .cpu_addr  (bus_mem_addr),
        .cpu_wdata (bus_mem_wdata),
        .cpu_wen   (bus_mem_wen),
        .cpu_size  (bus_mem_size),
        .cpu_rdata (bus_mem_rdata),
        .cpu_ack   (bus_mem_ack),
        .cpu_fault (bus_mem_fault),

        // Tile port (from tile engine)
        .tile_req  (tile_mem_req),
        .tile_addr (tile_mem_addr),
        .tile_wen  (tile_mem_wen),
        .tile_wdata(tile_mem_wdata),
        .tile_accept(tile_mem_accept),
        .tile_rdata(tile_mem_rdata),
        .tile_ack  (tile_mem_ack),
        .tile_error(tile_mem_error),
        .tile_fault_addr(tile_mem_fault_addr),

        // External forward
        .ext_req   (mem_ext_req),
        .ext_addr  (mem_ext_addr),
        .ext_wdata (mem_ext_wdata),
        .ext_wen   (mem_ext_wen),
        .ext_size  (mem_ext_size),
        .ext_rdata (mem_ext_rdata),
        .ext_ack   (mem_ext_ack)
    );

    // ========================================================================
    // External Memory Controller
    // ========================================================================
    // Tile engine ext port (512-bit burst)
    wire        ext_tile_req;
    wire [63:0] ext_tile_addr;
    wire        ext_tile_wen;
    wire [511:0]ext_tile_wdata;
    wire [511:0]ext_tile_rdata;
    wire        ext_tile_ack;
    wire        ext_tile_accept;
    wire        ext_tile_cancel;
    wire        ext_tile_error;
    wire [63:0] ext_tile_fault_addr;
    wire        ext_tile_word_done;

    // The tile engines route every address that is not in a bank to this
    // port.  Only a 64-byte span wholly inside external memory or the video
    // window reaches the controller, which keeps the low 32 address bits.
    // Any other span lies outside the memory map: it is answered here, in
    // the cycle after the request, with an error at its address and no
    // memory traffic, and its engine takes a bus fault.
    wire [64:0] ext_tile_end = {1'b0, ext_tile_addr} + 65'd64;
    wire ext_tile_mapped =
        ((ext_tile_addr >= {32'd0, EXT_MEM_BASE}) &&
         (ext_tile_end <= {1'b0, EXT_MEM_LIMIT})) ||
        ((ext_tile_addr >= {32'd0, MP64_VRAM_BASE_ADDR}) &&
         (ext_tile_end <= {1'b0, VRAM_LIMIT}));
    wire        xm_tile_accept;
    wire        xm_tile_ack;
    wire        xm_tile_error;
    wire [63:0] xm_tile_fault_addr;
    reg         unmapped_tile_resp;
    reg         unmapped_tile_seen;
    reg  [63:0] unmapped_tile_addr;

    always @(posedge sys_clk) begin
        if (!sys_rst_n) begin
            unmapped_tile_resp <= 1'b0;
            unmapped_tile_seen <= 1'b0;
            unmapped_tile_addr <= 64'd0;
        end else begin
            unmapped_tile_resp <= 1'b0;
            if (!ext_tile_req)
                unmapped_tile_seen <= 1'b0;
            if (ext_tile_req && !ext_tile_mapped && !unmapped_tile_seen) begin
                unmapped_tile_resp <= 1'b1;
                unmapped_tile_seen <= 1'b1;
                unmapped_tile_addr <= ext_tile_addr;
            end
        end
    end

    assign ext_tile_accept = xm_tile_accept | unmapped_tile_resp;
    assign ext_tile_ack    = xm_tile_ack    | unmapped_tile_resp;
    assign ext_tile_error  = xm_tile_error  | unmapped_tile_resp;
    assign ext_tile_fault_addr =
        unmapped_tile_resp ? unmapped_tile_addr : xm_tile_fault_addr;

    // PHY interface (internal 32-bit addr + phy_ack)
    wire        extmem_phy_req;
    wire [31:0] extmem_phy_addr;
    wire [63:0] extmem_phy_wdata;
    wire        extmem_phy_wen;
    wire [63:0] extmem_phy_rdata;
    wire        extmem_phy_ack;
    wire        extmem_phy_cancel;
    wire [3:0]  extmem_phy_burst_len;

    // ---- 64-bit port clients: the core path, then one per chiplet port ----
    wire         xm_req;
    wire [63:0]  xm_addr;
    wire [63:0]  xm_wdata;
    wire         xm_wen;
    wire [1:0]   xm_size;
    wire [3:0]   xm_burst_len;
    wire [511:0] xm_burst_wdata;
    wire [63:0]  xm_rdata;
    wire         xm_ack;
    wire         xm_last;
    wire         xm_error;

    // The chiplet bridges' client ports (Chiplet Ports section below).
    wire [CP_W-1:0]     cp_m_req;
    wire [CP_W*64-1:0]  cp_m_addr;
    wire [CP_W*64-1:0]  cp_m_wdata;
    wire [CP_W-1:0]     cp_m_wen;
    wire [CP_W*2-1:0]   cp_m_size;
    wire [CP_W*4-1:0]   cp_m_burst_len;
    wire [CP_W*512-1:0] cp_m_burst_wdata;
    wire [CP_W-1:0]     cp_m_ack;
    wire [CP_W-1:0]     cp_m_last;
    wire [CP_W-1:0]     cp_m_error;
    wire [CP_W*8-1:0]   cp_m_weight;
    wire [CP_W*16-1:0]  cp_m_bwlimit;
    reg  [7:0]          ext_core_weight;   // the core path's weight

    generate
        if (NUM_CHIPLET_PORTS > 0) begin : g_extmem_arb
            localparam integer XM_CLIENTS = 1 + NUM_CHIPLET_PORTS;
            localparam integer XM_BITS    = $clog2(XM_CLIENTS);
            wire [XM_CLIENTS-1:0] xc_ack;
            wire [XM_CLIENTS-1:0] xc_last;
            wire [XM_CLIENTS-1:0] xc_error;

            mp64_extmem_arb #(
                .N_CLIENTS   (XM_CLIENTS),
                .CLIENT_BITS (XM_BITS)
            ) u_extmem_arb (
                .clk           (sys_clk),
                .rst_n         (sys_rst_n),
                .c_req         ({cp_m_req,         mem_ext_req}),
                .c_addr        ({cp_m_addr,        mem_ext_addr}),
                .c_wdata       ({cp_m_wdata,       mem_ext_wdata}),
                .c_wen         ({cp_m_wen,         mem_ext_wen}),
                .c_size        ({cp_m_size,        mem_ext_size}),
                .c_burst_len   ({cp_m_burst_len,   4'd1}),
                .c_burst_wdata ({cp_m_burst_wdata, 512'd0}),
                .c_ack         (xc_ack),
                .c_last        (xc_last),
                .c_error       (xc_error),
                .c_rdata       (mem_ext_rdata),
                .c_weight      ({cp_m_weight,      ext_core_weight}),
                .c_bwlimit     ({cp_m_bwlimit,     16'd0}),
                .ext_req       (xm_req),
                .ext_addr      (xm_addr),
                .ext_wdata     (xm_wdata),
                .ext_wen       (xm_wen),
                .ext_size      (xm_size),
                .ext_burst_len (xm_burst_len),
                .ext_burst_wdata(xm_burst_wdata),
                .ext_rdata     (xm_rdata),
                .ext_ack       (xm_ack),
                .ext_last      (xm_last),
                .ext_error     (xm_error)
            );
            assign mem_ext_ack = xc_ack[0];
            assign cp_m_ack    = xc_ack[XM_CLIENTS-1:1];
            assign cp_m_last   = xc_last[XM_CLIENTS-1:1];
            assign cp_m_error  = xc_error[XM_CLIENTS-1:1];
        end else begin : g_no_extmem_arb
            assign xm_req         = mem_ext_req;
            assign xm_addr        = mem_ext_addr;
            assign xm_wdata       = mem_ext_wdata;
            assign xm_wen         = mem_ext_wen;
            assign xm_size        = mem_ext_size;
            assign xm_burst_len   = 4'd1;
            assign xm_burst_wdata = 512'd0;
            assign mem_ext_rdata  = xm_rdata;
            assign mem_ext_ack    = xm_ack;
            assign cp_m_ack       = {CP_W{1'b0}};
            assign cp_m_last      = {CP_W{1'b0}};
            assign cp_m_error     = {CP_W{1'b0}};
        end
    endgenerate

    mp64_extmem u_extmem (
        .clk             (sys_clk),
        .rst_n           (sys_rst_n),

        // 64-bit port: the core path and the chiplet ports, arbitrated above
        .cpu_req         (xm_req),
        .cpu_addr        (xm_addr[31:0]),
        .cpu_wdata       (xm_wdata),
        .cpu_wen         (xm_wen),
        .cpu_size        (xm_size),
        .cpu_burst_len   (xm_burst_len),
        .cpu_burst_wdata (xm_burst_wdata),
        .cpu_rdata       (xm_rdata),
        .cpu_ack         (xm_ack),
        .cpu_last        (xm_last),
        .cpu_error       (xm_error),

        // Tile port: mapped spans only (see ext_tile_mapped above)
        .tile_req  (ext_tile_req && ext_tile_mapped),
        .tile_addr (ext_tile_addr[31:0]),
        .tile_wdata(ext_tile_wdata),
        .tile_wen  (ext_tile_wen),
        .tile_cancel(ext_tile_cancel),
        .tile_accept(xm_tile_accept),
        .tile_rdata(ext_tile_rdata),
        .tile_ack  (xm_tile_ack),
        .tile_error(xm_tile_error),
        .tile_fault_addr(xm_tile_fault_addr),
        .tile_word_done(ext_tile_word_done),

        // PHY
        .phy_req       (extmem_phy_req),
        .phy_addr      (extmem_phy_addr),
        .phy_wdata     (extmem_phy_wdata),
        .phy_wen       (extmem_phy_wen),
        .phy_ready     (phy_ready),
        .phy_rdata     (extmem_phy_rdata),
        .phy_ack       (extmem_phy_ack),
        .phy_error     (phy_error),
        .phy_cancel    (extmem_phy_cancel),
        .phy_cancel_done(phy_cancel_done),
        .phy_burst_len (extmem_phy_burst_len)
    );

    // Adapt internal 32-bit PHY to external 64-bit / rvalid/ready interface
    assign phy_req       = extmem_phy_req;
    assign phy_addr      = {32'd0, extmem_phy_addr};
    assign phy_wen       = extmem_phy_wen;
    assign phy_wdata     = extmem_phy_wdata;
    assign phy_burst_len = {4'd0, extmem_phy_burst_len};
    assign phy_cancel    = extmem_phy_cancel;
    assign extmem_phy_rdata = phy_rdata;
    assign extmem_phy_ack   = phy_rvalid;

    // ========================================================================
    // Tile Memory Port Arbiter
    // ========================================================================
    // Production has seven physical sources: full-core-private engines occupy
    // lanes 0..3 and microcluster-private engines lanes 4..6.  Parameter-
    // reduced verification builds compact only the instantiated requestors.
    localparam integer TILE_SOURCE_COUNT = NUM_CORES + NUM_CLUSTERS;
    localparam integer TILE_OWNER_BITS =
        (TILE_SOURCE_COUNT <= 1) ? 1 : $clog2(TILE_SOURCE_COUNT);
    localparam integer FULL_TILE_SOURCE_COUNT = NUM_CORES;
    localparam integer CLUSTER_TILE_SOURCE_BASE = NUM_CORES;

    wire        core_tile_req      [0:NUM_CORES-1];
    wire [31:0] core_tile_addr     [0:NUM_CORES-1];
    wire        core_tile_wen      [0:NUM_CORES-1];
    wire [511:0]core_tile_wdata    [0:NUM_CORES-1];
    wire        core_ext_tile_req  [0:NUM_CORES-1];
    wire [63:0] core_ext_tile_addr [0:NUM_CORES-1];
    wire        core_ext_tile_wen  [0:NUM_CORES-1];
    wire [511:0]core_ext_tile_wdata[0:NUM_CORES-1];
    wire        core_tile_source_cancel[0:NUM_CORES-1];
    wire        core_tacc_xfer_req [0:NUM_CORES-1];
    wire        core_tacc_xfer_store[0:NUM_CORES-1];
    wire        core_tacc_xfer_ext [0:NUM_CORES-1];
    wire        core_tacc_xfer_link[0:NUM_CORES-1];
    wire [7:0]  core_tacc_xfer_port[0:NUM_CORES-1];
    wire [63:0] core_tacc_xfer_base[0:NUM_CORES-1];
    wire [3:0]  core_tacc_xfer_format_ew[0:NUM_CORES-1];
    wire [7:0]  core_tacc_xfer_token[0:NUM_CORES-1];
    wire [2047:0] core_tacc_xfer_store_image[0:NUM_CORES-1];
    wire        core_tacc_xfer_cancel[0:NUM_CORES-1];
    wire        core_tacc_xfer_finish[0:NUM_CORES-1];
    wire        core_tacc_xfer_done[0:NUM_CORES-1];
    wire [7:0]  core_tacc_xfer_response_token[0:NUM_CORES-1];
    wire [2:0]  core_tacc_xfer_fault[0:NUM_CORES-1];
    wire [63:0] core_tacc_xfer_fault_addr[0:NUM_CORES-1];
    wire [2047:0] core_tacc_xfer_load_image[0:NUM_CORES-1];

    wire [TILE_SOURCE_COUNT-1:0]     tile_src_req_bus;
    wire [TILE_SOURCE_COUNT*32-1:0]  tile_src_addr_bus;
    wire [TILE_SOURCE_COUNT-1:0]     tile_src_wen_bus;
    wire [TILE_SOURCE_COUNT*512-1:0] tile_src_wdata_bus;
    wire [TILE_SOURCE_COUNT-1:0]     ext_tile_src_req_bus;
    wire [TILE_SOURCE_COUNT*64-1:0]  ext_tile_src_addr_bus;
    wire [TILE_SOURCE_COUNT-1:0]     ext_tile_src_wen_bus;
    wire [TILE_SOURCE_COUNT*512-1:0] ext_tile_src_wdata_bus;
    wire [TILE_SOURCE_COUNT-1:0] tile_src_ack;
    wire [TILE_SOURCE_COUNT-1:0] ext_tile_src_ack;
    wire [TILE_SOURCE_COUNT-1:0] tile_src_error;
    wire [TILE_SOURCE_COUNT-1:0] ext_tile_src_error;
    wire [TILE_SOURCE_COUNT*64-1:0] tile_src_fault_addr;
    wire [TILE_SOURCE_COUNT*64-1:0] ext_tile_src_fault_addr;
    wire [TILE_SOURCE_COUNT-1:0] tile_src_cancel;
    wire [TILE_SOURCE_COUNT-1:0] tile_src_cancel_done;
    wire [TILE_SOURCE_COUNT-1:0] tile_src_accept;
    wire [TILE_SOURCE_COUNT-1:0] tile_engine_source_cancel;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_req;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_store;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_ext;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_link;
    wire [TILE_SOURCE_COUNT*8-1:0] tacc_stage_port;
    wire [TILE_SOURCE_COUNT*64-1:0] tacc_stage_base;
    wire [TILE_SOURCE_COUNT*4-1:0] tacc_stage_format_ew;
    wire [TILE_SOURCE_COUNT*8-1:0] tacc_stage_token;
    wire [TILE_SOURCE_COUNT*2048-1:0] tacc_stage_store_image;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_cancel;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_finish;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_done;
    wire [TILE_SOURCE_COUNT-1:0] tacc_stage_stall_cycle;
    wire [TILE_SOURCE_COUNT*8-1:0] tacc_stage_response_token;
    wire [TILE_SOURCE_COUNT*3-1:0] tacc_stage_fault;
    wire [TILE_SOURCE_COUNT*64-1:0] tacc_stage_fault_addr;
    wire [2047:0] tacc_stage_result_image;
    wire [TILE_SOURCE_COUNT-1:0] tacc_beat_req;
    wire        tacc_beat_ext;
    wire [63:0] tacc_beat_addr;
    wire        tacc_beat_wen;
    wire [511:0] tacc_beat_wdata;
    wire [TILE_SOURCE_COUNT-1:0] tacc_port_cancel;
    wire [TILE_SOURCE_COUNT-1:0] tacc_port_ack =
        tile_src_ack | ext_tile_src_ack;
    wire [TILE_SOURCE_COUNT-1:0] tacc_port_error =
        tile_src_error | ext_tile_src_error;
    wire [TILE_SOURCE_COUNT*64-1:0] tacc_port_fault_addr;
    wire [TILE_SOURCE_COUNT-1:0] cluster_disable_cancel;
    wire       tile_write_commit;
    wire [TILE_OWNER_BITS-1:0] tile_write_owner;
    wire       tile_write_ext;
    wire [63:0]tile_write_addr;
    wire       tile_ext_word_owner_valid;
    wire [TILE_OWNER_BITS-1:0] tile_ext_word_owner;

    genvar tai;
    generate
        for (tai = 0; tai < NUM_CORES;
             tai = tai + 1) begin : g_full_tile_arb_lane
            localparam [TILE_OWNER_BITS-1:0] TILE_OWNER = tai;

            assign tile_src_req_bus[tai] =
                tacc_beat_req[tai] ? !tacc_beat_ext :
                core_tile_req[tai];
            assign tile_src_addr_bus[tai*32 +: 32] =
                tacc_beat_req[tai] ? tacc_beat_addr[31:0] :
                core_tile_addr[tai];
            assign tile_src_wen_bus[tai] =
                tacc_beat_req[tai] ? tacc_beat_wen :
                core_tile_wen[tai];
            assign tile_src_wdata_bus[tai*512 +: 512] =
                tacc_beat_req[tai] ? tacc_beat_wdata :
                core_tile_wdata[tai];
            assign ext_tile_src_req_bus[tai] =
                tacc_beat_req[tai] ? tacc_beat_ext :
                core_ext_tile_req[tai];
            assign ext_tile_src_addr_bus[tai*64 +: 64] =
                tacc_beat_req[tai] ? tacc_beat_addr :
                core_ext_tile_addr[tai];
            assign ext_tile_src_wen_bus[tai] =
                tacc_beat_req[tai] ? tacc_beat_wen :
                core_ext_tile_wen[tai];
            assign ext_tile_src_wdata_bus[tai*512 +: 512] =
                tacc_beat_req[tai] ? tacc_beat_wdata :
                core_ext_tile_wdata[tai];

            assign tacc_stage_req[tai] = core_tacc_xfer_req[tai];
            assign tacc_stage_store[tai] = core_tacc_xfer_store[tai];
            assign tacc_stage_ext[tai] = core_tacc_xfer_ext[tai];
            assign tacc_stage_link[tai] = core_tacc_xfer_link[tai];
            assign tacc_stage_port[tai*8 +: 8] = core_tacc_xfer_port[tai];
            assign tacc_stage_base[tai*64 +: 64] =
                core_tacc_xfer_base[tai];
            assign tacc_stage_format_ew[tai*4 +: 4] =
                core_tacc_xfer_format_ew[tai];
            assign tacc_stage_token[tai*8 +: 8] =
                core_tacc_xfer_token[tai];
            assign tacc_stage_store_image[tai*2048 +: 2048] =
                core_tacc_xfer_store_image[tai];
            assign tacc_stage_cancel[tai] =
                core_tacc_xfer_cancel[tai];
            assign tacc_stage_finish[tai] =
                core_tacc_xfer_finish[tai];
            assign core_tacc_xfer_done[tai] =
                tacc_stage_done[tai];
            assign core_tacc_xfer_response_token[tai] =
                tacc_stage_response_token[tai*8 +: 8];
            assign core_tacc_xfer_fault[tai] =
                tacc_stage_fault[tai*3 +: 3];
            assign core_tacc_xfer_fault_addr[tai] =
                tacc_stage_fault_addr[tai*64 +: 64];
            assign core_tacc_xfer_load_image[tai] =
                tacc_stage_result_image;
            assign core_tacc_xfer_stall_cycle[tai] =
                tacc_stage_stall_cycle[tai];
            assign core_perf_extmem_word[tai] =
                ext_tile_word_done &&
                tile_ext_word_owner_valid &&
                tile_ext_word_owner == TILE_OWNER;
            assign cluster_disable_cancel[tai] = 1'b0;
            assign tile_engine_source_cancel[tai] =
                core_tile_source_cancel[tai];
        end

        for (tai = 0; tai < NUM_CLUSTERS;
             tai = tai + 1) begin : g_cluster_tile_arb_lane
            localparam integer TILE_LANE = CLUSTER_TILE_SOURCE_BASE + tai;
            assign tile_src_req_bus[TILE_LANE] =
                tacc_beat_req[TILE_LANE] ? !tacc_beat_ext :
                cluster_tile_req[tai];
            assign tile_src_addr_bus[TILE_LANE*32 +: 32] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_addr[31:0] :
                cluster_tile_addr[tai];
            assign tile_src_wen_bus[TILE_LANE] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_wen :
                cluster_tile_wen[tai];
            assign tile_src_wdata_bus[TILE_LANE*512 +: 512] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_wdata :
                cluster_tile_wdata[tai];
            assign ext_tile_src_req_bus[TILE_LANE] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_ext :
                cluster_ext_tile_req[tai];
            assign ext_tile_src_addr_bus[TILE_LANE*64 +: 64] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_addr :
                cluster_ext_tile_addr[tai];
            assign ext_tile_src_wen_bus[TILE_LANE] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_wen :
                cluster_ext_tile_wen[tai];
            assign ext_tile_src_wdata_bus[TILE_LANE*512 +: 512] =
                tacc_beat_req[TILE_LANE] ? tacc_beat_wdata :
                cluster_ext_tile_wdata[tai];
            assign cluster_tile_rdata[tai] = tile_mem_rdata;
            assign cluster_tile_ack[tai] = tile_src_ack[TILE_LANE];
            assign cluster_tile_error[tai] =
                tile_src_error[TILE_LANE];
            assign cluster_tile_fault_addr[tai] =
                tile_src_fault_addr[TILE_LANE*64 +: 64];
            assign cluster_ext_tile_rdata[tai] = ext_tile_rdata;
            assign cluster_ext_tile_ack[tai] =
                ext_tile_src_ack[TILE_LANE];
            assign cluster_ext_tile_error[tai] =
                ext_tile_src_error[TILE_LANE];
            assign cluster_ext_tile_fault_addr[tai] =
                ext_tile_src_fault_addr[TILE_LANE*64 +: 64];

            assign tacc_stage_req[TILE_LANE] =
                cluster_tacc_xfer_req[tai];
            assign tacc_stage_store[TILE_LANE] =
                cluster_tacc_xfer_store[tai];
            assign tacc_stage_ext[TILE_LANE] =
                cluster_tacc_xfer_ext[tai];
            assign tacc_stage_link[TILE_LANE] =
                cluster_tacc_xfer_link[tai];
            assign tacc_stage_port[TILE_LANE*8 +: 8] =
                cluster_tacc_xfer_port[tai];
            assign tacc_stage_base[TILE_LANE*64 +: 64] =
                cluster_tacc_xfer_base[tai];
            assign tacc_stage_format_ew[TILE_LANE*4 +: 4] =
                cluster_tacc_xfer_format_ew[tai];
            assign tacc_stage_token[TILE_LANE*8 +: 8] =
                cluster_tacc_xfer_token[tai];
            assign tacc_stage_store_image[
                TILE_LANE*2048 +: 2048] =
                cluster_tacc_xfer_store_image[tai];
            assign tacc_stage_cancel[TILE_LANE] =
                cluster_tacc_xfer_cancel[tai] ||
                !sysinfo_cluster_en[tai];
            assign tacc_stage_finish[TILE_LANE] =
                cluster_tacc_xfer_finish[tai];
            assign cluster_tacc_xfer_done[tai] =
                tacc_stage_done[TILE_LANE];
            assign cluster_tacc_xfer_response_token[tai] =
                tacc_stage_response_token[TILE_LANE*8 +: 8];
            assign cluster_tacc_xfer_fault[tai] =
                tacc_stage_fault[TILE_LANE*3 +: 3];
            assign cluster_tacc_xfer_fault_addr[tai] =
                tacc_stage_fault_addr[TILE_LANE*64 +: 64];
            assign cluster_tacc_xfer_load_image[tai] =
                tacc_stage_result_image;
            assign cluster_tacc_xfer_stall_cycle[tai] =
                tacc_stage_stall_cycle[TILE_LANE];
            assign cluster_disable_cancel[TILE_LANE] =
                !sysinfo_cluster_en[tai];
            assign tile_engine_source_cancel[TILE_LANE] =
                cluster_tile_source_cancel[tai];
        end

        for (tai = 0; tai < TILE_SOURCE_COUNT;
             tai = tai + 1) begin : g_tacc_fault_mux
            assign tacc_port_fault_addr[tai*64 +: 64] =
                ext_tile_src_ack[tai] ?
                ext_tile_src_fault_addr[tai*64 +: 64] :
                tile_src_fault_addr[tai*64 +: 64];
        end
    endgenerate

    assign tile_src_cancel =
        tacc_port_cancel | cluster_disable_cancel |
        tile_engine_source_cancel;

    // A STORE into a chiplet's window leaves the stage as one write to the
    // bridge of its port (Chiplet Ports section below).
    wire         tacc_link_valid;
    wire         tacc_link_ready;
    wire [7:0]   tacc_link_port;
    wire [63:0]  tacc_link_addr;
    wire [511:0] tacc_link_data;
    wire [7:0]   tacc_link_len;
    wire [7:0]   tacc_link_zeros;
    wire         tacc_link_cancel;
    wire         tacc_link_done;
    wire         tacc_link_error;
    wire         tacc_link_cancel_done;

    mp64_tacc_transfer #(
        .SOURCE_COUNT(TILE_SOURCE_COUNT),
        .OWNER_BITS  (TILE_OWNER_BITS),
        .TOKEN_BITS  (TACC_EPOCH_BITS)
    ) u_tacc_transfer (
        .clk                (sys_clk),
        .rst                (rst_h),
        .req                (tacc_stage_req),
        .req_store          (tacc_stage_store),
        .req_ext            (tacc_stage_ext),
        .req_link           (tacc_stage_link),
        .req_port           (tacc_stage_port),
        .req_base           (tacc_stage_base),
        .req_format_ew      (tacc_stage_format_ew),
        .req_token          (tacc_stage_token),
        .req_store_image    (tacc_stage_store_image),
        .req_cancel         (tacc_stage_cancel),
        .finish             (tacc_stage_finish),
        .port_ack           (tacc_port_ack),
        .port_error         (tacc_port_error),
        .port_fault_addr    (tacc_port_fault_addr),
        .tile_rdata         (tile_mem_rdata),
        .ext_rdata          (ext_tile_rdata),
        .port_cancel_done   (tile_src_cancel_done),
        .beat_req           (tacc_beat_req),
        .beat_ext           (tacc_beat_ext),
        .beat_addr          (tacc_beat_addr),
        .beat_wen           (tacc_beat_wen),
        .beat_wdata         (tacc_beat_wdata),
        .port_cancel        (tacc_port_cancel),
        .stall_cycle        (tacc_stage_stall_cycle),
        .done               (tacc_stage_done),
        .response_token     (tacc_stage_response_token),
        .response_fault     (tacc_stage_fault),
        .response_fault_addr(tacc_stage_fault_addr),
        .result_image       (tacc_stage_result_image),
        .link_valid         (tacc_link_valid),
        .link_ready         (tacc_link_ready),
        .link_port          (tacc_link_port),
        .link_addr          (tacc_link_addr),
        .link_data          (tacc_link_data),
        .link_len           (tacc_link_len),
        .link_zeros         (tacc_link_zeros),
        .link_cancel        (tacc_link_cancel),
        .link_done          (tacc_link_done),
        .link_error         (tacc_link_error),
        .link_cancel_done   (tacc_link_cancel_done)
    );

    mp64_tile_port_arbiter #(
        .SOURCE_COUNT(TILE_SOURCE_COUNT),
        .OWNER_BITS  (TILE_OWNER_BITS)
    ) u_tile_port_arbiter (
        .clk            (sys_clk),
        .rst            (rst_h),
        .src_tile_req   (tile_src_req_bus),
        .src_tile_addr  (tile_src_addr_bus),
        .src_tile_wen   (tile_src_wen_bus),
        .src_tile_wdata (tile_src_wdata_bus),
        .src_tile_ack   (tile_src_ack),
        .src_tile_error (tile_src_error),
        .src_tile_fault_addr(tile_src_fault_addr),
        .src_ext_req    (ext_tile_src_req_bus),
        .src_ext_addr   (ext_tile_src_addr_bus),
        .src_ext_wen    (ext_tile_src_wen_bus),
        .src_ext_wdata  (ext_tile_src_wdata_bus),
        .src_ext_ack    (ext_tile_src_ack),
        .src_ext_error  (ext_tile_src_error),
        .src_ext_fault_addr(ext_tile_src_fault_addr),
        .src_cancel     (tile_src_cancel),
        .src_accept     (tile_src_accept),
        .src_cancel_done(tile_src_cancel_done),
        .tile_req       (tile_mem_req),
        .tile_addr      (tile_mem_addr),
        .tile_wen       (tile_mem_wen),
        .tile_wdata     (tile_mem_wdata),
        .tile_accept    (tile_mem_accept),
        .tile_ack       (tile_mem_ack),
        .tile_error     (tile_mem_error),
        .tile_fault_addr(tile_mem_fault_addr),
        .tile_cancel    (tile_mem_cancel),
        .ext_req        (ext_tile_req),
        .ext_addr       (ext_tile_addr),
        .ext_wen        (ext_tile_wen),
        .ext_wdata      (ext_tile_wdata),
        .ext_accept     (ext_tile_accept),
        .ext_ack        (ext_tile_ack),
        .ext_error      (ext_tile_error),
        .ext_fault_addr (ext_tile_fault_addr),
        .ext_cancel     (ext_tile_cancel),
        .write_commit   (tile_write_commit),
        .write_owner    (tile_write_owner),
        .write_ext      (tile_write_ext),
        .write_addr     (tile_write_addr),
        .ext_word_owner_valid(tile_ext_word_owner_valid),
        .ext_word_owner (tile_ext_word_owner)
    );

`ifndef SYNTHESIS
    // A tile engine cannot issue ordinary lane traffic while its TACC
    // instruction owns that engine.  This makes every one-cycle stage beat
    // unconditionally capturable in the lane's sole arbiter slot; fail
    // closed if later integration ever breaks that invariant.
    always @(posedge sys_clk) begin
        if (!rst_h && |(tacc_beat_req & ~tile_src_accept))
            $fatal(1, "TACC beat was not captured by its source lane");
    end
`endif

    // Read data is shared physically, but ACK is returned only to the captured
    // owner.  Each full-core write invalidates only its paired private
    // I-cache; cluster tile writes remain explicitly noncoherent to full cores.
    genvar fti;
    generate
        for (fti = 0; fti < NUM_CORES;
             fti = fti + 1) begin : g_full_tile
            localparam [TILE_OWNER_BITS-1:0] TILE_OWNER = fti;
            localparam [TACC_CALLER_BITS-1:0] TACC_CALLER = fti;
            wire status_mine =
                core_tacc_status_raw[fti][TACC_STATUS_BIT_CLAIMED] &&
                core_tacc_status_raw[fti][
                    TACC_STATUS_OWNER_MSB:TACC_STATUS_OWNER_LSB] ==
                core_tile_caller_id[fti];

            assign core_tacc_status[fti] =
                (core_tacc_status_raw[fti] &
                 ~(64'd1 << TACC_STATUS_BIT_MINE)) |
                (status_mine ?
                 (64'd1 << TACC_STATUS_BIT_MINE) : 64'd0);
            assign core_tile_icache_inv_line[fti] =
                tile_write_commit && tile_write_owner == TILE_OWNER;
            assign core_tile_icache_inv_addr[fti] =
                tile_write_ext ? tile_write_addr
                               : {tile_write_addr[63:6], 6'd0};

            mp64_tile #(
                    .TACC_CALLER_BASE (TACC_CALLER),
                    .TACC_CALLER_COUNT(1),
                    .TACC_BANK0_LIMIT (BANK0_SIZE),
                    .TACC_EXT_LIMIT   (EXT_MEM_LIMIT),
                    .TACC_VRAM_BASE   (
                        {32'd0, MP64_VRAM_BASE_ADDR}),
                    .TACC_VRAM_LIMIT  (VRAM_LIMIT),
                    .TACC_HBW_LIMIT   (HBW_LIMIT),
                    .TACC_WINDOW_BASE (MP64_CHIPLET_WINDOW_BASE),
                    .TACC_WINDOW_BITS (CHIPLET_WINDOW_BITS),
                    .TACC_WINDOW_PORTS(NUM_CHIPLET_PORTS)
                ) u_tile (
                    .clk       (sys_clk),
                    .rst_n     (sys_rst_n),
                    .engine_reset(core_domain_reset[fti]),
                    .caller_cancel(4'b0000),
                    .caller_epochs({(4*TACC_EPOCH_BITS){1'b0}}),
                    .engine_epoch(core_tile_engine_epoch[fti]),

                    .csr_wen       (core_csr_wen[fti]),
                    .csr_addr      (core_csr_addr[fti]),
                    .csr_wdata     (core_csr_wdata[fti]),
                    .csr_rdata     (core_csr_rdata[fti]),
                    .mex_valid     (core_mex_valid[fti]),
                    .mex_ss        (core_mex_ss[fti]),
                    .mex_op        (core_mex_op[fti]),
                    .mex_funct     (core_mex_funct[fti]),
                    .mex_funct_byte(core_mex_funct_byte[fti]),
                    .mex_gpr_val   (core_mex_gpr_val[fti]),
                    .mex_imm8      (core_mex_imm8[fti]),
                    .mex_ext_mod   (core_mex_ext_mod[fti]),
                    .mex_ext_active(core_mex_ext_active[fti]),
                    .mex_caller_id (core_tile_caller_id[fti]),
                    .mex_priv      (core_tile_priv[fti]),
                    .mex_mpu_base  (core_tile_mpu_base[fti]),
                    .mex_mpu_limit (core_tile_mpu_limit[fti]),
                    .mex_mpu_enabled(core_tile_mpu_enabled[fti]),
                    .mex_allow_cluster_spad(
                        core_tile_allow_cluster_spad[fti]),
                    .mex_engine_epoch(core_tile_engine_epoch[fti]),
                    .mex_caller_epoch({TACC_EPOCH_BITS{1'b0}}),
                    .mex_caller_slot(2'd0),
                    .mex_retire    (1'b1),
                    .mex_done      (core_mex_done[fti]),
                    .mex_zero_valid(core_mex_zero_valid[fti]),
                    .mex_zero      (core_mex_zero[fti]),
                    .mex_busy      (core_mex_busy[fti]),
                    .mex_fault     (core_mex_fault[fti]),
                    .mex_fault_addr(core_mex_fault_addr[fti]),
                    .mex_stall_cycle(core_mex_stall_cycle[fti]),

                    .tacc_status_raw(core_tacc_status_raw[fti]),
                    .tacc_ctl_valid(core_tacc_ctl_valid[fti]),
                    .tacc_ctl_caller_id(core_tile_caller_id[fti]),
                    .tacc_ctl_priv (core_tile_priv[fti]),
                    .tacc_ctl_wdata(core_tacc_ctl_wdata[fti]),
                    .tacc_ctl_done (core_tacc_ctl_done[fti]),
                    .tacc_ctl_fault(core_tacc_ctl_fault[fti]),

                    .tacc_xfer_req (core_tacc_xfer_req[fti]),
                    .tacc_xfer_store(core_tacc_xfer_store[fti]),
                    .tacc_xfer_ext (core_tacc_xfer_ext[fti]),
                    .tacc_xfer_link(core_tacc_xfer_link[fti]),
                    .tacc_xfer_port(core_tacc_xfer_port[fti]),
                    .tacc_xfer_base(core_tacc_xfer_base[fti]),
                    .tacc_xfer_format_ew(
                        core_tacc_xfer_format_ew[fti]),
                    .tacc_xfer_token(core_tacc_xfer_token[fti]),
                    .tacc_xfer_store_image(
                        core_tacc_xfer_store_image[fti]),
                    .tacc_xfer_cancel(core_tacc_xfer_cancel[fti]),
                    .tacc_xfer_finish(core_tacc_xfer_finish[fti]),
                    .tacc_xfer_done(core_tacc_xfer_done[fti]),
                    .tacc_xfer_response_token(
                        core_tacc_xfer_response_token[fti]),
                    .tacc_xfer_fault(core_tacc_xfer_fault[fti]),
                    .tacc_xfer_fault_addr(
                        core_tacc_xfer_fault_addr[fti]),
                    .tacc_xfer_load_image(
                        core_tacc_xfer_load_image[fti]),

                    .legacy_acc_state(core_legacy_acc_state[fti]),
                    .legacy_acc_wen(core_legacy_acc_wen[fti]),
                    .legacy_acc_wdata(core_legacy_acc_wdata[fti]),
                    .cfg_load      (1'b0),
                    .cfg_tmode     (64'd0),
                    .cfg_tctrl     (64'd0),
                    .cfg_tsrc0     (64'd0),
                    .cfg_tsrc1     (64'd0),
                    .cfg_tdst      (64'd0),
                    .cfg_sb        (64'd0),
                    .cfg_sr        (64'd0),
                    .cfg_sc        (64'd0),
                    .cfg_sw        (64'd0),
                    .cfg_tstride_r (64'd0),
                    .cfg_tstride_c (64'd0),
                    .cfg_ttile_h   (64'd0),
                    .cfg_ttile_w   (64'd0),
                    .acc_zero_consumed(
                        core_acc_zero_consumed[fti]),

                    .tile_req      (core_tile_req[fti]),
                    .tile_addr     (core_tile_addr[fti]),
                    .tile_wen      (core_tile_wen[fti]),
                    .tile_wdata    (core_tile_wdata[fti]),
                    .tile_rdata    (tile_mem_rdata),
                    .tile_ack      (tile_src_ack[fti]),
                    .tile_error    (tile_src_error[fti]),
                    .tile_fault_addr(
                        tile_src_fault_addr[fti*64 +: 64]),

                    .ext_tile_req  (core_ext_tile_req[fti]),
                    .ext_tile_addr (core_ext_tile_addr[fti]),
                    .ext_tile_wen  (core_ext_tile_wen[fti]),
                    .ext_tile_wdata(core_ext_tile_wdata[fti]),
                    .ext_tile_rdata(ext_tile_rdata),
                    .ext_tile_ack  (ext_tile_src_ack[fti]),
                    .ext_tile_error(ext_tile_src_error[fti]),
                    .ext_tile_fault_addr(
                        ext_tile_src_fault_addr[fti*64 +: 64]),
                    .tile_source_cancel(
                        core_tile_source_cancel[fti])
            );
        end
    endgenerate

`ifndef SYNTHESIS
    initial begin
        if (NUM_CORES < 1 || NUM_CORES > FULL_TILE_SOURCE_COUNT)
            $fatal(1, "mp64_soc supports one to four full cores");
        // The windows must hold an image and fit below twice their base.
        if (NUM_CHIPLET_PORTS > 0 &&
            (CHIPLET_WINDOW_BITS < 8 ||
             (NUM_CHIPLET_PORTS * (65'd1 << CHIPLET_WINDOW_BITS)) >
                 {1'b0, MP64_CHIPLET_WINDOW_BASE}))
            $fatal(1, "mp64_soc: chiplet windows do not fit their space");
        if (NUM_CLUSTERS < 1 || NUM_CLUSTERS > 3)
            $fatal(1, "mp64_soc supports one to three microclusters");
    end
`endif

    // ========================================================================
    // ========================================================================
    // Port I/O Bridge — Remap CSR and Combinational Address Translation
    // ========================================================================
    // Remap table: 7 entries (ports 1-7), each holding a 12-bit target
    // MMIO address.  When an OUT/INP bus transaction arrives with the
    // bus_mmio_port_io sideband asserted and the bridge is enabled, the
    // raw MMIO address (which encodes the port number in addr[11:9]) is
    // replaced by the remap entry before peripheral decode.
    //
    // CSR at MMIO 0x880-0x88F (16 bytes):
    //   +0x00  PORT1_REMAP   (bits [11:0] = target MMIO address)
    //   +0x02  PORT2_REMAP
    //   +0x04  PORT3_REMAP
    //   +0x06  PORT4_REMAP
    //   +0x08  PORT5_REMAP
    //   +0x0A  PORT6_REMAP
    //   +0x0C  PORT7_REMAP
    //   +0x0E  BRIDGE_CTRL   (bits [6:0] = per-port enable mask, bit p-1 = port p)
    // -----------------------------------------------------------------------

    reg [11:0] port_remap_1, port_remap_2, port_remap_3, port_remap_4,
               port_remap_5, port_remap_6, port_remap_7;
    reg [6:0]  port_bridge_en;

    wire mmio_sel_port_bridge = bus_mmio_req && !bus_mmio_port_io
                              && (bus_mmio_addr[11:4] == 8'h88);  // 0x880-0x88F

    // CSR write (supports both byte and halfword/wider aligned accesses)
    always @(posedge sys_clk or negedge sys_rst_n) begin
        if (!sys_rst_n) begin
            port_remap_1   <= 12'd0;
            port_remap_2   <= 12'd0;
            port_remap_3   <= 12'd0;
            port_remap_4   <= 12'd0;
            port_remap_5   <= 12'd0;
            port_remap_6   <= 12'd0;
            port_remap_7   <= 12'd0;
            port_bridge_en <= 7'd0;
        end else if (mmio_sel_port_bridge && bus_mmio_wen) begin
            if (bus_mmio_size == BUS_BYTE) begin
                case (bus_mmio_addr[3:0])
                    4'h0: port_remap_1[7:0]  <= bus_mmio_wdata[7:0];
                    4'h1: port_remap_1[11:8] <= bus_mmio_wdata[3:0];
                    4'h2: port_remap_2[7:0]  <= bus_mmio_wdata[7:0];
                    4'h3: port_remap_2[11:8] <= bus_mmio_wdata[3:0];
                    4'h4: port_remap_3[7:0]  <= bus_mmio_wdata[7:0];
                    4'h5: port_remap_3[11:8] <= bus_mmio_wdata[3:0];
                    4'h6: port_remap_4[7:0]  <= bus_mmio_wdata[7:0];
                    4'h7: port_remap_4[11:8] <= bus_mmio_wdata[3:0];
                    4'h8: port_remap_5[7:0]  <= bus_mmio_wdata[7:0];
                    4'h9: port_remap_5[11:8] <= bus_mmio_wdata[3:0];
                    4'hA: port_remap_6[7:0]  <= bus_mmio_wdata[7:0];
                    4'hB: port_remap_6[11:8] <= bus_mmio_wdata[3:0];
                    4'hC: port_remap_7[7:0]  <= bus_mmio_wdata[7:0];
                    4'hD: port_remap_7[11:8] <= bus_mmio_wdata[3:0];
                    4'hE: port_bridge_en     <= bus_mmio_wdata[6:0];
                    default: ;
                endcase
            end else begin
                case (bus_mmio_addr[3:1])
                    3'd0: port_remap_1   <= bus_mmio_wdata[11:0];
                    3'd1: port_remap_2   <= bus_mmio_wdata[11:0];
                    3'd2: port_remap_3   <= bus_mmio_wdata[11:0];
                    3'd3: port_remap_4   <= bus_mmio_wdata[11:0];
                    3'd4: port_remap_5   <= bus_mmio_wdata[11:0];
                    3'd5: port_remap_6   <= bus_mmio_wdata[11:0];
                    3'd6: port_remap_7   <= bus_mmio_wdata[11:0];
                    3'd7: port_bridge_en <= bus_mmio_wdata[6:0];
                    default: ;
                endcase
            end
        end
    end

    // CSR read
    reg [63:0] port_bridge_rdata;
    always @(*) begin
        port_bridge_rdata = 64'd0;
        if (bus_mmio_size == BUS_BYTE) begin
            case (bus_mmio_addr[3:0])
                4'h0: port_bridge_rdata[7:0] = port_remap_1[7:0];
                4'h1: port_bridge_rdata[3:0] = port_remap_1[11:8];
                4'h2: port_bridge_rdata[7:0] = port_remap_2[7:0];
                4'h3: port_bridge_rdata[3:0] = port_remap_2[11:8];
                4'h4: port_bridge_rdata[7:0] = port_remap_3[7:0];
                4'h5: port_bridge_rdata[3:0] = port_remap_3[11:8];
                4'h6: port_bridge_rdata[7:0] = port_remap_4[7:0];
                4'h7: port_bridge_rdata[3:0] = port_remap_4[11:8];
                4'h8: port_bridge_rdata[7:0] = port_remap_5[7:0];
                4'h9: port_bridge_rdata[3:0] = port_remap_5[11:8];
                4'hA: port_bridge_rdata[7:0] = port_remap_6[7:0];
                4'hB: port_bridge_rdata[3:0] = port_remap_6[11:8];
                4'hC: port_bridge_rdata[7:0] = port_remap_7[7:0];
                4'hD: port_bridge_rdata[3:0] = port_remap_7[11:8];
                4'hE: port_bridge_rdata[6:0] = port_bridge_en;
                default: ;
            endcase
        end else begin
            case (bus_mmio_addr[3:1])
                3'd0: port_bridge_rdata[11:0] = port_remap_1;
                3'd1: port_bridge_rdata[11:0] = port_remap_2;
                3'd2: port_bridge_rdata[11:0] = port_remap_3;
                3'd3: port_bridge_rdata[11:0] = port_remap_4;
                3'd4: port_bridge_rdata[11:0] = port_remap_5;
                3'd5: port_bridge_rdata[11:0] = port_remap_6;
                3'd6: port_bridge_rdata[11:0] = port_remap_7;
                3'd7: port_bridge_rdata[6:0]  = port_bridge_en;
                default: ;
            endcase
        end
    end

    // Combinational remap: select remap target and per-port enable
    reg [11:0] port_remap_sel;
    reg        port_en_sel;
    always @(*) begin
        case (bus_mmio_addr[11:9])
            3'd1: begin port_remap_sel = port_remap_1; port_en_sel = port_bridge_en[0]; end
            3'd2: begin port_remap_sel = port_remap_2; port_en_sel = port_bridge_en[1]; end
            3'd3: begin port_remap_sel = port_remap_3; port_en_sel = port_bridge_en[2]; end
            3'd4: begin port_remap_sel = port_remap_4; port_en_sel = port_bridge_en[3]; end
            3'd5: begin port_remap_sel = port_remap_5; port_en_sel = port_bridge_en[4]; end
            3'd6: begin port_remap_sel = port_remap_6; port_en_sel = port_bridge_en[5]; end
            3'd7: begin port_remap_sel = port_remap_7; port_en_sel = port_bridge_en[6]; end
            default: begin port_remap_sel = 12'd0; port_en_sel = 1'b0; end
        endcase
    end

    wire        mmio_req_eff  = bus_mmio_req && (!bus_mmio_port_io || port_en_sel);
    wire [11:0] mmio_addr_eff = (bus_mmio_port_io && port_en_sel)
                              ? port_remap_sel : bus_mmio_addr;

    // MMIO Peripheral Decoder
    // ========================================================================
    // The bus arbiter presents a single mmio port with 12-bit address.
    // We decode the upper bits to select peripherals.

    // Peripheral select signals (use remapped address and enable gate for port I/O)
    wire mmio_sel_uart   = mmio_req_eff && (mmio_addr_eff[11:8] == 4'h0); // 0x000
    wire mmio_sel_timer  = mmio_req_eff && (mmio_addr_eff[11:8] == 4'h1); // 0x100
    // Each storage unit's controller answers in its own 128-byte window.
    wire [DISK_UNITS-1:0] mmio_sel_disk;
    genvar dsel;
    generate
        for (dsel = 0; dsel < DISK_UNITS; dsel = dsel + 1) begin : g_disk_sel
            assign mmio_sel_disk[dsel] = mmio_req_eff
                && (mmio_addr_eff[11:7] == DISK_UNIT_WINDOW[dsel*5 +: 5]);
        end
    endgenerate
    wire mmio_sel_nic    = mmio_req_eff && (mmio_addr_eff[11:8] == 4'h4); // 0x400
    wire mmio_sel_mbox   = mmio_req_eff &&
                           ((mmio_addr_eff[11:4] == 8'h50) ||
                            (mmio_addr_eff[11:6] == 6'b011000));
                           // Mailbox 0x500-0x50F, spinlocks 0x600-0x63F.
    wire mmio_sel_aes    = mmio_req_eff && (mmio_addr_eff[11:7] == 5'b01110); // 0x700-0x77F
    wire mmio_sel_sha3   = mmio_req_eff && (mmio_addr_eff[11:7] == 5'b01111)
                                         && (mmio_addr_eff[6:5] != 2'b11);// 0x780-0x7DF (96 bytes)
    wire mmio_sel_trng   = mmio_req_eff && (mmio_addr_eff[11:5] == 7'b1000000);// 0x800-0x81F
    wire mmio_sel_ntt    = mmio_req_eff && (mmio_addr_eff[11:6] == 6'b100011);// 0x8C0-0x8FF
    wire mmio_sel_kem    = mmio_req_eff && (mmio_addr_eff[11:6] == 6'b100100);// 0x900-0x93F
    wire mmio_sel_wots   = mmio_req_eff && (mmio_addr_eff[11:5] == 7'b1000101);// 0x8A0-0x8BF
    // Keep the aperture selected for malformed transfers so the bus reports
    // one target fault, but never present a partial/illegal access to the
    // controller itself.  All reads are byte-wide; only +00..+0A are writable.
    wire wots_access_shape_valid =
        (bus_mmio_size == BUS_BYTE) &&
        (!bus_mmio_wen || (mmio_addr_eff[4:0] <= 5'h0a));
    wire mmio_sel_rtc    = mmio_req_eff && (mmio_addr_eff[11:5] == 7'b1011000); // 0xB00-0xB1F
    // Chiplet ports: 0xE00-0xEFF, 64-bit registers reached by aligned 64-bit
    // accesses.  Any other shape goes unanswered and ends as a bus fault.
    wire mmio_sel_chiplet = mmio_req_eff && (NUM_CHIPLET_PORTS > 0) &&
                            (mmio_addr_eff[11:8] == 4'hE) &&
                            (bus_mmio_size == BUS_DWORD) &&
                            (mmio_addr_eff[2:0] == 3'b000);

    // SysInfo occupies the exact half-open range [0x300, 0x378).  Reject a
    // misaligned or crossing request as one bus access instead of allowing the
    // first byte to alias a valid register.
    wire [3:0] sysinfo_access_bytes = 4'd1 << bus_mmio_size;
    wire [12:0] sysinfo_access_end = {1'b0, mmio_addr_eff}
                                       + sysinfo_access_bytes - 13'd1;
    wire sysinfo_access_aligned =
        (bus_mmio_size == BUS_BYTE) ||
        (bus_mmio_size == BUS_HALF  && mmio_addr_eff[0]   == 1'b0) ||
        (bus_mmio_size == BUS_WORD  && mmio_addr_eff[1:0] == 2'b00) ||
        (bus_mmio_size == BUS_DWORD && mmio_addr_eff[2:0] == 3'b000);
    wire mmio_sel_sysinfo = mmio_req_eff
                            && (mmio_addr_eff >= 12'h300)
                            && (sysinfo_access_end < 13'h378)
                            && sysinfo_access_aligned;

    reg [63:0] sysinfo_write_mask;
    reg [63:0] sysinfo_read_mask;
    always @(*) begin
        case (bus_mmio_size)
            BUS_BYTE:  sysinfo_write_mask = 64'h0000_0000_0000_00FF
                                             << (mmio_addr_eff[2:0] * 8);
            BUS_HALF:  sysinfo_write_mask = 64'h0000_0000_0000_FFFF
                                             << (mmio_addr_eff[2:0] * 8);
            BUS_WORD:  sysinfo_write_mask = 64'h0000_0000_FFFF_FFFF
                                             << (mmio_addr_eff[2:0] * 8);
            default:   sysinfo_write_mask = 64'hFFFF_FFFF_FFFF_FFFF;
        endcase

        case (bus_mmio_size)
            BUS_BYTE:  sysinfo_read_mask = 64'h0000_0000_0000_00FF;
            BUS_HALF:  sysinfo_read_mask = 64'h0000_0000_0000_FFFF;
            BUS_WORD:  sysinfo_read_mask = 64'h0000_0000_FFFF_FFFF;
            default:   sysinfo_read_mask = 64'hFFFF_FFFF_FFFF_FFFF;
        endcase
    end

    // ---- Peripheral instances -----------------------------------------------

    // UART
    wire [7:0]  uart_rdata_raw;
    wire        uart_ack;

    mp64_uart #(
        .CLK_FREQ  (CLOCK_HZ),
        .BAUD_RATE (115200)
    ) u_uart (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_uart),
        .addr  (mmio_addr_eff[3:0]),
        .wdata (bus_mmio_wdata[7:0]),
        .wen   (bus_mmio_wen),
        .rdata (uart_rdata_raw),
        .ack   (uart_ack),
        .irq   (irq_uart_w),
        .tx    (uart_txd),
        .rx    (uart_rxd)
    );

    // Timer
    wire [7:0]  timer_rdata_raw;
    wire        timer_ack;

    mp64_timer u_timer (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_timer),
        .addr  (mmio_addr_eff[3:0]),
        .wdata (bus_mmio_wdata[7:0]),
        .wen   (bus_mmio_wen),
        .rdata (timer_rdata_raw),
        .ack   (timer_ack),
        .irq   (irq_timer_w)
    );

    // Storage units (SD card SPI): one controller and one card slot each, in
    // unit order.  The slots' pins are gathered here so that one instance
    // serves every unit.
    wire [DISK_UNITS*8-1:0] disk_rdata_raw;
    wire [DISK_UNITS-1:0]   disk_ack;
    wire [DISK_UNITS-1:0]   disk_spi_clk;
    wire [DISK_UNITS-1:0]   disk_spi_mosi;
    wire [DISK_UNITS-1:0]   disk_spi_cs_n;
    wire [DISK_UNITS-1:0]   disk_spi_miso =
        {sd3_miso, sd2_miso, sd1_miso, sd_miso};
    wire [DISK_UNITS-1:0]   disk_card_present =
        {sd3_card_present, sd2_card_present, sd1_card_present, sd_card_present};
    wire [DISK_UNITS-1:0]   disk_slot_write_protected =
        {sd3_write_protected, 1'b0, 1'b0, sd_write_protected};
    // A protected unit's card is write-protected while present; an empty
    // slot shows no protection, as in the emulator and simulator.
    wire [DISK_UNITS-1:0]   disk_card_write_protected =
        (DISK_UNIT_PROTECTED & disk_card_present)
        | (~DISK_UNIT_PROTECTED & disk_slot_write_protected);

    assign {sd3_sck,  sd2_sck,  sd1_sck,  sd_sck}  = disk_spi_clk;
    assign {sd3_mosi, sd2_mosi, sd1_mosi, sd_mosi} = disk_spi_mosi;
    assign {sd3_cs_n, sd2_cs_n, sd1_cs_n, sd_cs_n} = disk_spi_cs_n;

    genvar du;
    generate
        for (du = 0; du < DISK_UNITS; du = du + 1) begin : g_disk
            mp64_disk #(
                .TOTAL_SECTORS  (DISK_UNIT_SECTORS[du*32 +: 32]),
                .DMA_BASE_ADDR  (64'd0),
                .DMA_LIMIT_ADDR (BANK0_SIZE),
                .DMA1_BASE_ADDR ({32'd0, EXT_MEM_BASE}),
                .DMA1_LIMIT_ADDR(EXT_MEM_LIMIT),
                .DMA2_BASE_ADDR ({32'd0, MP64_VRAM_BASE_ADDR}),
                .DMA2_LIMIT_ADDR(VRAM_LIMIT),
                .DMA3_BASE_ADDR ({32'd0, MP64_HBW_BASE_ADDR}),
                .DMA3_LIMIT_ADDR(HBW_LIMIT)
            ) u_disk (
                .clk   (sys_clk),
                .rst_n (sys_rst_n),
                .req   (mmio_sel_disk[du]),
                .addr  (mmio_addr_eff[5:0]),
                .wdata (bus_mmio_wdata[7:0]),
                .wen   (bus_mmio_wen),
                .rdata (disk_rdata_raw[du*8 +: 8]),
                .ack   (disk_ack[du]),
                .dma_req   (disk_unit_dma_req[du]),
                .dma_addr  (disk_unit_dma_addr[du*64 +: 64]),
                .dma_wdata (disk_unit_dma_wdata[du*8 +: 8]),
                .dma_wen   (disk_unit_dma_wen[du]),
                .dma_rdata (disk_unit_dma_rdata),
                .dma_ack   (disk_unit_dma_ack[du]),
                .dma_err   (disk_unit_dma_err[du]),
                .card_present          (disk_card_present[du]),
                .card_write_protected  (disk_card_write_protected[du]),
                .spi_clk   (disk_spi_clk[du]),
                .spi_mosi  (disk_spi_mosi[du]),
                .spi_miso  (disk_spi_miso[du]),
                .spi_cs_n  (disk_spi_cs_n[du])
            );
        end
    endgenerate

    mp64_byte_dma_arbiter #(
        .MASTERS (DISK_UNITS)
    ) u_disk_dma_arbiter (
        .clk        (sys_clk),
        .rst_n      (sys_rst_n),
        .m_req      (disk_unit_dma_req),
        .m_addr     (disk_unit_dma_addr),
        .m_wdata    (disk_unit_dma_wdata),
        .m_wen      (disk_unit_dma_wen),
        .m_rdata    (disk_unit_dma_rdata),
        .m_ack      (disk_unit_dma_ack),
        .m_err      (disk_unit_dma_err),
        .port_req   (disk_dma_req),
        .port_addr  (disk_dma_addr),
        .port_wdata (disk_dma_wdata),
        .port_wen   (disk_dma_wen),
        .port_rdata (disk_dma_rdata),
        .port_ack   (disk_dma_ack),
        .port_err   (disk_dma_err)
    );

    // NIC
    wire [7:0]  nic_rdata_raw;
    wire        nic_ack;

    mp64_nic u_nic (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_nic),
        .addr  (mmio_addr_eff[6:0]),
        .wdata (bus_mmio_wdata[7:0]),
        .wen   (bus_mmio_wen),
        .rdata (nic_rdata_raw),
        .ack   (nic_ack),
        .irq   (irq_nic_w),
        .dma_req   (nic_dma_req),
        .dma_addr  (nic_dma_addr),
        .dma_wdata (nic_dma_wdata),
        .dma_wen   (nic_dma_wen),
        .dma_rdata (nic_dma_rdata),
        .dma_ack   (nic_dma_ack),
        .phy_tx_valid (nic_tx_valid),
        .phy_tx_data  (nic_tx_data),
        .phy_tx_ready (nic_tx_ready),
        .phy_rx_valid (nic_rx_valid),
        .phy_rx_data  (nic_rx_data),
        .phy_rx_ready (nic_rx_ready),
        .phy_link_up  (nic_link_up)
    );

    // ========================================================================
    // Chiplet Ports
    // ========================================================================
    // One bridge per port.  The window at CHIPLET_BASE holds three shared
    // registers and, from +0x80, the register block of the selected port:
    //   +0x00 PORT_COUNT   [7:0] ports built  [15:8] ID of port 0
    //                      [23:16] lent ranges per port
    //                      [31:24] W, each window being 2^W bytes (read-only)
    //   +0x08 PORT_SEL     port whose block appears at +0x80
    //   +0x10 EXT_CORE_QOS [7:0] the core path's weight at external memory
    //   +0x80 ...          the selected port's block (mp64_chiplet_port.v)
    // PORT_SEL is shared, so the software that owns the window serializes
    // its use.
    localparam integer CP_RANGE_BITS =
        (CHIPLET_RANGES <= 1) ? 1 : $clog2(CHIPLET_RANGES);

    reg  [7:0]         chiplet_port_sel;
    wire [CP_W*64-1:0] cp_reg_rdata;
    wire [CP_W-1:0]    cp_mb_db_valid;
    wire [CP_W*MP64_CORE_ID_BITS-1:0] cp_mb_db_src;
    wire [CP_W-1:0]    cp_mb_take_valid;
    wire [CP_W*MP64_CORE_ID_BITS-1:0] cp_mb_take_src;
    wire [CP_W-1:0]    cp_mb_send_valid;
    wire [CP_W*MP64_CORE_ID_BITS-1:0] cp_mb_send_dst;

    wire chiplet_sel_shared = mmio_sel_chiplet && !mmio_addr_eff[7];
    wire chiplet_sel_block  = mmio_sel_chiplet &&  mmio_addr_eff[7];

    // The image stage's write goes to the bridge of its port, and only that
    // bridge answers it.
    wire [CP_W-1:0] cp_bw_sel;
    wire [CP_W-1:0] cp_bw_ready;
    wire [CP_W-1:0] cp_bw_done;
    wire [CP_W-1:0] cp_bw_error;
    wire [CP_W-1:0] cp_bw_cancel_done;
    assign tacc_link_ready       = |(cp_bw_ready & cp_bw_sel);
    assign tacc_link_done        = |(cp_bw_done & cp_bw_sel);
    assign tacc_link_error       = |(cp_bw_error & cp_bw_sel);
    assign tacc_link_cancel_done = |(cp_bw_cancel_done & cp_bw_sel);

    always @(posedge sys_clk) begin
        if (!sys_rst_n) begin
            chiplet_port_sel <= 8'd0;
            ext_core_weight  <= 8'd1;
        end else if (chiplet_sel_shared && bus_mmio_wen) begin
            case (mmio_addr_eff[6:3])
                4'h1: chiplet_port_sel <= bus_mmio_wdata[7:0];
                4'h2: ext_core_weight  <= bus_mmio_wdata[7:0];
                default: ;
            endcase
        end
    end

    genvar cpi;
    generate
        for (cpi = 0; cpi < CP_W; cpi = cpi + 1) begin : g_chiplet_port
            assign cp_bw_sel[cpi] = (tacc_link_port == cpi);
            if (NUM_CHIPLET_PORTS > 0) begin : g_port
                localparam [63:0] PORT_WINDOW =
                    MP64_CHIPLET_WINDOW_BASE +
                    ((64'd0 + cpi) << CHIPLET_WINDOW_BITS);
                mp64_chiplet_port #(
                    .RANGES     (CHIPLET_RANGES),
                    .RANGE_BITS (CP_RANGE_BITS),
                    .PORT_ID    (CHIPLET_ID_BASE + cpi),
                    .EXT_BASE   ({32'd0, EXT_MEM_BASE}),
                    .EXT_LIMIT  (EXT_MEM_LIMIT),
                    .WINDOW_BASE(PORT_WINDOW)
                ) u_port (
                    .clk          (sys_clk),
                    .rst_n        (sys_rst_n),
                    .reg_sel      (chiplet_sel_block &&
                                   chiplet_port_sel == cpi),
                    .reg_wen      (bus_mmio_wen),
                    .reg_idx      (mmio_addr_eff[6:3]),
                    .reg_wdata    (bus_mmio_wdata),
                    .reg_rdata    (cp_reg_rdata[cpi*64 +: 64]),
                    .lk_rq_valid  (cl_rq_valid[cpi]),
                    .lk_rq_ready  (cl_rq_ready[cpi]),
                    .lk_rq_addr   (cl_rq_addr[cpi*64 +: 64]),
                    .lk_rq_wdata  (cl_rq_wdata[cpi*64 +: 64]),
                    .lk_rq_wen    (cl_rq_wen[cpi]),
                    .lk_rq_size   (cl_rq_size[cpi*2 +: 2]),
                    .lk_rq_len    (cl_rq_len[cpi*8 +: 8]),
                    .lk_rq_cancel (cl_rq_cancel[cpi]),
                    .lk_rs_valid  (cl_rs_valid[cpi]),
                    .lk_rs_ready  (cl_rs_ready[cpi]),
                    .lk_rs_rdata  (cl_rs_rdata[cpi*64 +: 64]),
                    .lk_rs_code   (cl_rs_code[cpi*2 +: 2]),
                    .lk_rs_last   (cl_rs_last[cpi]),
                    .lk_dbt_valid (cl_dbt_valid[cpi]),
                    .lk_dbt_ready (cl_dbt_ready[cpi]),
                    .lk_dbt_src   (cl_dbt_src[cpi*8 +: 8]),
                    .lk_dbr_valid (cl_dbr_valid[cpi]),
                    .lk_dbr_ready (cl_dbr_ready[cpi]),
                    .lk_dbr_dst   (cl_dbr_dst[cpi*8 +: 8]),
                    .lk_wq_valid  (cl_wq_valid[cpi]),
                    .lk_wq_ready  (cl_wq_ready[cpi]),
                    .lk_wq_addr   (cl_wq_addr[cpi*64 +: 64]),
                    .lk_wq_data   (cl_wq_data[cpi*512 +: 512]),
                    .lk_wq_len    (cl_wq_len[cpi*8 +: 8]),
                    .lk_wq_zeros  (cl_wq_zeros[cpi*8 +: 8]),
                    .lk_wq_cancel (cl_wq_cancel[cpi]),
                    .lk_wa_valid  (cl_wa_valid[cpi]),
                    .lk_wa_ready  (cl_wa_ready[cpi]),
                    .lk_wa_code   (cl_wa_code[cpi*2 +: 2]),
                    .bw_valid     (tacc_link_valid && cp_bw_sel[cpi]),
                    .bw_ready     (cp_bw_ready[cpi]),
                    .bw_addr      (tacc_link_addr),
                    .bw_data      (tacc_link_data),
                    .bw_len       (tacc_link_len),
                    .bw_zeros     (tacc_link_zeros),
                    .bw_cancel    (tacc_link_cancel && cp_bw_sel[cpi]),
                    .bw_done      (cp_bw_done[cpi]),
                    .bw_error     (cp_bw_error[cpi]),
                    .bw_cancel_done(cp_bw_cancel_done[cpi]),
                    .sb_present   (cl_sb_present[cpi]),
                    .sb_rst_n     (cl_sb_rst_n[cpi]),
                    .sb_stop_req  (cl_sb_stop_req[cpi]),
                    .sb_stopped   (cl_sb_stopped[cpi]),
                    .sb_ready     (cl_sb_ready[cpi]),
                    .sb_id_req    (cl_sb_id_req[cpi]),
                    .sb_id_index  (cl_sb_id_index[cpi*8 +: 8]),
                    .sb_id_ack    (cl_sb_id_ack[cpi]),
                    .sb_id_data   (cl_sb_id_data[cpi*64 +: 64]),
                    .sb_boot_addr (cl_sb_boot_addr[cpi*64 +: 64]),
                    .sb_boot_len  (cl_sb_boot_len[cpi*64 +: 64]),
                    .sb_boot_arg  (cl_sb_boot_arg[cpi*64 +: 64]),
                    .m_req          (cp_m_req[cpi]),
                    .m_addr         (cp_m_addr[cpi*64 +: 64]),
                    .m_wdata        (cp_m_wdata[cpi*64 +: 64]),
                    .m_wen          (cp_m_wen[cpi]),
                    .m_size         (cp_m_size[cpi*2 +: 2]),
                    .m_burst_len    (cp_m_burst_len[cpi*4 +: 4]),
                    .m_burst_wdata  (cp_m_burst_wdata[cpi*512 +: 512]),
                    .m_ack          (cp_m_ack[cpi]),
                    .m_last         (cp_m_last[cpi]),
                    .m_error        (cp_m_error[cpi]),
                    .m_rdata        (xm_rdata),
                    .m_weight       (cp_m_weight[cpi*8 +: 8]),
                    .m_bwlimit      (cp_m_bwlimit[cpi*16 +: 16]),
                    .mb_db_valid  (cp_mb_db_valid[cpi]),
                    .mb_db_src    (cp_mb_db_src[
                        cpi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS]),
                    .mb_take_valid(cp_mb_take_valid[cpi]),
                    .mb_take_src  (cp_mb_take_src[
                        cpi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS]),
                    .mb_send_valid(cp_mb_send_valid[cpi]),
                    .mb_send_dst  (cp_mb_send_dst[
                        cpi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS])
                );
            end else begin : g_no_port
                assign cp_reg_rdata[cpi*64 +: 64]    = 64'd0;
                assign cl_rq_ready[cpi]              = 1'b0;
                assign cl_rs_valid[cpi]              = 1'b0;
                assign cl_rs_rdata[cpi*64 +: 64]     = 64'd0;
                assign cl_rs_code[cpi*2 +: 2]        = 2'd0;
                assign cl_rs_last[cpi]               = 1'b0;
                assign cl_dbt_valid[cpi]             = 1'b0;
                assign cl_dbt_src[cpi*8 +: 8]        = 8'd0;
                assign cl_dbr_ready[cpi]             = 1'b0;
                assign cl_wq_valid[cpi]              = 1'b0;
                assign cl_wq_addr[cpi*64 +: 64]      = 64'd0;
                assign cl_wq_data[cpi*512 +: 512]    = 512'd0;
                assign cl_wq_len[cpi*8 +: 8]         = 8'd0;
                assign cl_wq_zeros[cpi*8 +: 8]       = 8'd0;
                assign cl_wq_cancel[cpi]             = 1'b0;
                assign cl_wa_ready[cpi]              = 1'b0;
                assign cp_bw_ready[cpi]              = 1'b0;
                assign cp_bw_done[cpi]               = 1'b0;
                assign cp_bw_error[cpi]              = 1'b0;
                assign cp_bw_cancel_done[cpi]        = 1'b0;
                assign cl_sb_rst_n[cpi]              = 1'b0;
                assign cl_sb_stop_req[cpi]           = 1'b0;
                assign cl_sb_id_req[cpi]             = 1'b0;
                assign cl_sb_id_index[cpi*8 +: 8]    = 8'd0;
                assign cl_sb_boot_addr[cpi*64 +: 64] = 64'd0;
                assign cl_sb_boot_len[cpi*64 +: 64]  = 64'd0;
                assign cl_sb_boot_arg[cpi*64 +: 64]  = 64'd0;
                assign cp_m_req[cpi]                 = 1'b0;
                assign cp_m_addr[cpi*64 +: 64]       = 64'd0;
                assign cp_m_wdata[cpi*64 +: 64]      = 64'd0;
                assign cp_m_wen[cpi]                  = 1'b0;
                assign cp_m_size[cpi*2 +: 2]          = 2'd0;
                assign cp_m_burst_len[cpi*4 +: 4]     = 4'd1;
                assign cp_m_burst_wdata[cpi*512 +: 512] = 512'd0;
                assign cp_m_weight[cpi*8 +: 8]        = 8'd0;
                assign cp_m_bwlimit[cpi*16 +: 16]    = 16'd0;
                assign cp_mb_take_valid[cpi]         = 1'b0;
                assign cp_mb_take_src[
                    cpi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
                        {MP64_CORE_ID_BITS{1'b0}};
                assign cp_mb_send_valid[cpi]         = 1'b0;
                assign cp_mb_send_dst[
                    cpi*MP64_CORE_ID_BITS +: MP64_CORE_ID_BITS] =
                        {MP64_CORE_ID_BITS{1'b0}};
            end
        end
    endgenerate

    reg [63:0] chiplet_rdata;
    always @(*) begin
        chiplet_rdata = 64'd0;
        if (chiplet_sel_block) begin
            if (chiplet_port_sel < NUM_CHIPLET_PORTS)
                chiplet_rdata = cp_reg_rdata[chiplet_port_sel*64 +: 64];
        end else begin
            case (mmio_addr_eff[6:3])
                4'h0: chiplet_rdata = {32'd0, CHIPLET_WINDOW_BITS[7:0],
                                       CHIPLET_RANGES[7:0],
                                       CHIPLET_ID_BASE,
                                       NUM_CHIPLET_PORTS[7:0]};
                4'h1: chiplet_rdata = {56'd0, chiplet_port_sel};
                4'h2: chiplet_rdata = {56'd0, ext_core_weight};
                default: chiplet_rdata = 64'd0;
            endcase
        end
    end

    // Mailbox
    wire [7:0]  mbox_rdata_raw;
    wire        mbox_ack;

    // Each full core's CSR writes reach the mailbox, which acts on MBOX and
    // IPIACK, so a core signals and acknowledges without a bus transaction.
    wire [NUM_CORES-1:0]    mbox_csr_wen;
    wire [NUM_CORES*8-1:0]  mbox_csr_addr;
    wire [NUM_CORES*64-1:0] mbox_csr_wdata;
    genvar mci;
    generate
        for (mci = 0; mci < NUM_CORES; mci = mci + 1) begin : g_mbox_csr
            assign mbox_csr_wen[mci]            = core_csr_wen[mci];
            assign mbox_csr_addr[mci*8 +: 8]    = core_csr_addr[mci];
            assign mbox_csr_wdata[mci*64 +: 64] = core_csr_wdata[mci];
        end
    endgenerate

    mp64_mailbox #(
        .N_CORES        (NUM_CORES),
        .N_GLOBAL_CORES (NUM_GLOBAL_CORES),
        .N_PORTS        (NUM_CHIPLET_PORTS),
        .PORT_ID_BASE   (CHIPLET_ID_BASE)
    ) u_mailbox (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_mbox),
        .addr  (mmio_addr_eff[11:0]),
        .wdata (bus_mmio_wdata[7:0]),
        .wen   (bus_mmio_wen),
        .rdata (mbox_rdata_raw),
        .ack   (mbox_ack),
        .requester_valid(bus_mmio_requester_valid),
        .requester_id   (bus_mmio_requester_id),
        .ipi_out      (ipi_out),
        .csr_ipi_wen  (mbox_csr_wen),
        .csr_ipi_addr (mbox_csr_addr),
        .csr_ipi_wdata(mbox_csr_wdata),
        .csr_ipi_rdata(mbox_csr_rdata),
        .port_send_valid(cp_mb_send_valid),
        .port_send_dst  (cp_mb_send_dst),
        .port_take_valid(cp_mb_take_valid),
        .port_take_src  (cp_mb_take_src),
        .port_db_valid  (cp_mb_db_valid),
        .port_db_src    (cp_mb_db_src),
        .ef_out         (mbox_ef)
    );

    // ---- Crypto accelerators (64-bit data interfaces) ----------------------

    wire [63:0] aes_rdata;
    wire        aes_ack;
    wire        aes_irq;

    mp64_aes u_aes (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_aes),
        .addr  (mmio_addr_eff[6:0]),
        .wdata (bus_mmio_wdata),
        .wen   (bus_mmio_wen),
        .rdata (aes_rdata),
        .ack   (aes_ack),
        .irq   (aes_irq)
    );

    wire [63:0] sha3_rdata;
    wire        sha3_ack;
    wire        wots_active;
    wire        wots_sha_claim;
    wire        wots_sha_grant;
    wire        wots_sha_owned;
    wire        wots_sha_perm_req;
    wire [1599:0] wots_sha_state_in;
    wire [1599:0] wots_sha_state_out;
    wire        wots_sha_perm_busy;
    wire        wots_sha_perm_done;
    wire        wots_sha_release;
    wire        wots_sha_abort;

    mp64_sha3 u_sha3 (
        .clk             (sys_clk),
        .rst_n           (sys_rst_n),
        // The front end remains selected while WOTS owns the shared service,
        // so STATUS/ERROR never turn into target timeouts.
        .req             (mmio_sel_sha3),
        .addr            (mmio_addr_eff[6:0]),
        .wdata           (bus_mmio_wdata),
        .wen             (bus_mmio_wen),
        .size            (bus_mmio_size),
        .rdata           (sha3_rdata),
        .ack             (sha3_ack),
        .sha3_stream_en  (CRYPTO_CAPS[1]),
        .keccak_f1600_en (CRYPTO_CAPS[2]),

        .wots_claim      (wots_sha_claim),
        .wots_grant      (wots_sha_grant),
        .wots_owned      (wots_sha_owned),
        .wots_perm_req   (wots_sha_perm_req),
        .wots_state_in   (wots_sha_state_in),
        .wots_state_out  (wots_sha_state_out),
        .wots_perm_busy  (wots_sha_perm_busy),
        .wots_perm_done  (wots_sha_perm_done),
        .wots_release    (wots_sha_release),
        .wots_abort      (wots_sha_abort)
    );

    // Checked WOTS controller, qualified through the production DMA, Bank 0,
    // and shared-Keccak path before CRYPTO_CAPS.WOTS_CHAIN was published.
    wire [63:0] wots_rdata;
    wire        wots_ack;

    mp64_wots #(
        .BANK0_SIZE  (BANK0_SIZE),
        .N_BUS_PORTS (N_BUS_PORTS)
    ) u_wots (
        .clk            (sys_clk),
        .rst_n          (sys_rst_n),
        .req            (mmio_sel_wots && wots_access_shape_valid),
        .addr           (mmio_addr_eff[4:0]),
        .wdata          (bus_mmio_wdata),
        .wen            (bus_mmio_wen),
        .size           (bus_mmio_size),
        .rdata          (wots_rdata),
        .ack            (wots_ack),
        .active         (wots_active),
        .dma_valid      (wots_dma_valid),
        .dma_addr       (wots_dma_addr),
        .dma_accept     (wots_dma_accept),
        .dma_rdata      (wots_dma_rdata),
        .dma_resp_valid (wots_dma_resp_valid),
        .dma_resp_code  (wots_dma_resp_code),
        .sha_claim      (wots_sha_claim),
        .sha_grant      (wots_sha_grant),
        .sha_owned      (wots_sha_owned),
        .sha_perm_req   (wots_sha_perm_req),
        .sha_state_in   (wots_sha_state_in),
        .sha_state_out  (wots_sha_state_out),
        .sha_perm_busy  (wots_sha_perm_busy),
        .sha_perm_done  (wots_sha_perm_done),
        .sha_release    (wots_sha_release),
        .sha_abort      (wots_sha_abort)
    );

    wire [63:0] trng_rdata;
    wire        trng_ack;

    mp64_trng u_trng (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_trng),
        .addr  (mmio_addr_eff[4:0]),
        .wdata (bus_mmio_wdata),
        .wen   (bus_mmio_wen),
        .rdata (trng_rdata),
        .ack   (trng_ack)
    );

    wire [63:0] ntt_rdata;
    wire        ntt_ack;

    mp64_ntt u_ntt (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_ntt),
        .addr  (mmio_addr_eff[5:0]),
        .wdata (bus_mmio_wdata),
        .wen   (bus_mmio_wen),
        .rdata (ntt_rdata),
        .ack   (ntt_ack)
    );

    wire [63:0] kem_rdata;
    wire        kem_ack;

    mp64_kem u_kem (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_kem),
        .addr  (mmio_addr_eff[5:0]),
        .wdata (bus_mmio_wdata),
        .wen   (bus_mmio_wen),
        .rdata (kem_rdata),
        .ack   (kem_ack)
    );

    // RTC
    wire [7:0]  rtc_rdata_raw;
    wire        rtc_ack;
    wire        irq_rtc_w;

    mp64_rtc #(
        .CLOCK_HZ (CLOCK_HZ)
    ) u_rtc (
        .clk   (sys_clk),
        .rst_n (sys_rst_n),
        .req   (mmio_sel_rtc),
        .addr  (mmio_addr_eff[4:0]),
        .wdata (bus_mmio_wdata[7:0]),
        .wen   (bus_mmio_wen),
        .rdata (rtc_rdata_raw),
        .ack   (rtc_ack),
        .irq   (irq_rtc_w),
        .uptime(rtc_uptime_w)
    );

    // ========================================================================
    // SysInfo writable register: cluster enable mask (offset 0x18)
    // ========================================================================
    always @(posedge sys_clk or negedge sys_rst_n) begin
        if (!sys_rst_n)
            sysinfo_cluster_en <= {64{1'b1}};  // all clusters enabled at reset
        else if (mmio_sel_sysinfo && bus_mmio_wen && mmio_addr_eff[6:3] == 4'h3)
            sysinfo_cluster_en <=
                (sysinfo_cluster_en & ~sysinfo_write_mask)
                | ((bus_mmio_wdata << (mmio_addr_eff[2:0] * 8))
                   & sysinfo_write_mask);
    end

    // ========================================================================
    // MMIO Read Data & Ack Mux
    // ========================================================================
    // The bus expects a single mmio_rdata/mmio_ack response.
    // We mux based on which peripheral was selected.

    reg [63:0] mmio_rdata_mux;
    reg        mmio_ack_mux;
    integer    disk_unit;

    always @(*) begin
        mmio_rdata_mux = 64'd0;
        mmio_ack_mux   = 1'b0;

        // 8-bit peripherals (zero-extend to 64 bits)
        if (mmio_sel_uart)    begin mmio_rdata_mux = {56'd0, uart_rdata_raw};  mmio_ack_mux = uart_ack;  end
        if (mmio_sel_timer)   begin mmio_rdata_mux = {56'd0, timer_rdata_raw}; mmio_ack_mux = timer_ack; end
        for (disk_unit = 0; disk_unit < DISK_UNITS; disk_unit = disk_unit + 1)
            if (mmio_sel_disk[disk_unit]) begin
                mmio_rdata_mux = {56'd0, disk_rdata_raw[disk_unit*8 +: 8]};
                mmio_ack_mux   = disk_ack[disk_unit];
            end
        if (mmio_sel_nic)     begin mmio_rdata_mux = {56'd0, nic_rdata_raw};   mmio_ack_mux = nic_ack;   end
        if (mmio_sel_mbox)    begin mmio_rdata_mux = {56'd0, mbox_rdata_raw};  mmio_ack_mux = mbox_ack;  end

// SysInfo (64-bit aligned register map, matches emulator devices.py)
        //   0x00  BOARD_ID_VER  — "MP64" + version 2.1
        //   0x08  BANK0_SIZE    — Bank 0 (system RAM) size in bytes
        //   0x10  NUM_CORES     — total core count (full + micro)
        //   0x18  CLUSTER_EN    — per-cluster enable mask (R/W)
        //   0x20  HBW_BASE      — HBW math RAM base address
        //   0x28  HBW_SIZE      — HBW region size in bytes
        //   0x30  INT_MEM_TOTAL — total internal memory in bytes
        //   0x38  EXT_MEM_BASE  — external memory base address
        //   0x40  EXT_MEM_SIZE  — external memory size in bytes
        //   0x48  NUM_FULL      — number of full (major) cores
        //   0x50  VRAM_BASE     — dedicated VRAM base address
        //   0x58  VRAM_SIZE     — dedicated VRAM size in bytes
        //   0x60  CRYPTO_CAPS   — independently qualified capabilities
        //   0x68  NUM_BUS_PORTS — weighted-arbiter requester count, including
        //                           the physical WOTS requester slot
        //   0x70  CHIPLET_PORTS — [7:0] chiplet ports built, [15:8] ID of
        //                           port 0, [23:16] lent ranges per port,
        //                           [31:24] W of the 2^W-byte windows; the
        //                           value of PORT_COUNT in the port window,
        //                           and zero on a die built without ports,
        //                           whose window answers nothing
        if (mmio_sel_sysinfo) begin
            case (mmio_addr_eff[6:3])  // 64-bit aligned: offset >> 3
                4'h0: mmio_rdata_mux = 64'h4D50_3634_0002_0001;  // BOARD_ID_VER
                4'h1: mmio_rdata_mux = BANK0_SIZE;               // 0x08
                4'h2: mmio_rdata_mux = NUM_ALL_CORES;            // 0x10
                4'h3: mmio_rdata_mux = sysinfo_cluster_en;       // 0x18 (R/W)
                4'h4: mmio_rdata_mux = {32'd0, MP64_HBW_BASE_ADDR};  // 0x20
                4'h5: mmio_rdata_mux = HBW_SIZE_BYTES;           // 0x28
                4'h6: mmio_rdata_mux = MEM_SIZE_BYTES;           // 0x30
                4'h7: mmio_rdata_mux = {32'd0, EXT_MEM_BASE};   // 0x38
                4'h8: mmio_rdata_mux = EXT_MEM_SIZE;             // 0x40
                4'h9: mmio_rdata_mux = {56'd0, NUM_CORES[7:0]};  // 0x48 NUM_FULL
                4'hA: mmio_rdata_mux = {32'd0, MP64_VRAM_BASE_ADDR};  // 0x50
                4'hB: mmio_rdata_mux = {32'd0, MP64_VRAM_DEFAULT_SIZE}; // 0x58
                4'hC: mmio_rdata_mux = CRYPTO_CAPS;              // 0x60
                4'hD: mmio_rdata_mux = N_BUS_PORTS;              // 0x68
                4'hE: mmio_rdata_mux = (NUM_CHIPLET_PORTS > 0)   // 0x70
                          ? {32'd0, CHIPLET_WINDOW_BITS[7:0],
                             CHIPLET_RANGES[7:0], CHIPLET_ID_BASE,
                             NUM_CHIPLET_PORTS[7:0]}
                          : 64'd0;
                default: mmio_rdata_mux = 64'd0;
            endcase
            mmio_rdata_mux = (mmio_rdata_mux
                               >> (mmio_addr_eff[2:0] * 8))
                              & sysinfo_read_mask;
            mmio_ack_mux = 1'b1;
        end

        // 64-bit crypto peripherals
        if (mmio_sel_aes)     begin mmio_rdata_mux = aes_rdata;   mmio_ack_mux = aes_ack;   end
        if (mmio_sel_sha3)    begin mmio_rdata_mux = sha3_rdata;  mmio_ack_mux = sha3_ack;  end
        if (mmio_sel_trng)    begin mmio_rdata_mux = trng_rdata;  mmio_ack_mux = trng_ack;  end
        if (mmio_sel_ntt)     begin mmio_rdata_mux = ntt_rdata;   mmio_ack_mux = ntt_ack;   end
        if (mmio_sel_kem)     begin mmio_rdata_mux = kem_rdata;   mmio_ack_mux = kem_ack;   end
        if (mmio_sel_wots)    begin mmio_rdata_mux = wots_rdata;  mmio_ack_mux = wots_ack;  end
        if (mmio_sel_rtc)     begin mmio_rdata_mux = {56'd0, rtc_rdata_raw}; mmio_ack_mux = rtc_ack; end
        if (mmio_sel_port_bridge) begin mmio_rdata_mux = port_bridge_rdata; mmio_ack_mux = 1'b1; end
        if (mmio_sel_chiplet) begin mmio_rdata_mux = chiplet_rdata; mmio_ack_mux = 1'b1; end
    end

    assign bus_mmio_rdata = mmio_rdata_mux;
    assign bus_mmio_ack   = mmio_ack_mux;

    // ========================================================================
    // Debug LEDs
    // ========================================================================
    reg [7:0] led_r;
    always @(posedge sys_clk) begin
        if (!sys_rst_n)
            led_r <= 8'h00;
        else
            led_r <= 8'hA5;   // heartbeat pattern (TODO: more useful status)
    end
    assign debug_leds = led_r;

endmodule
