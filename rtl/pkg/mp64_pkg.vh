// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
// ============================================================================
// mp64_pkg.vh — Megapad-64 Portable Parameter Package
// ============================================================================
//
// Technology-agnostic constants shared by all RTL modules.
//
// Contents:
//   §1  System-level defaults (overridable via module parameters)
//   §2  ISA instruction families & encodings
//   §3  ALU / CPU FSM shared encodings
//   §4  Tile engine encodings (MEX sub-ops, TMODE, reductions)
//   §5  CSR address map
//   §6  Memory & address map
//   §7  MMIO peripheral offsets & register maps
//   §8  Bus protocol constants
//   §9  Interrupt vectors
//   §10 Crypto / accelerator register maps
//
// Coding rules:
//   - `localparam` for architecture constants (ISA, CSR, MMIO layout)
//   - System tunables (clock freq, core count, memory depth) are passed
//     as module parameters — default values listed here for reference only.
//
// Verilog-2001.  No vendor primitives.
//

`ifndef MP64_PKG_VH
`define MP64_PKG_VH

// ============================================================================
// §1 — System-Level Defaults
// ============================================================================
// These are *reference* values.  Actual values flow as parameters from
// mp64_top → mp64_soc → each sub-module.

localparam MP64_CLOCK_HZ_DEFAULT   = 100_000_000;  // 100 MHz
localparam MP64_CELL               = 8;             // 8 bytes per cell (64-bit)
localparam MP64_TILE_BYTES         = 64;            // 64-byte tile
localparam MP64_TILE_BITS          = 512;           // 64 × 8
localparam MP64_MAX_REGS           = 16;            // 16 GPRs

// Multi-core defaults
localparam MP64_NUM_CORES_DEFAULT       = 4;
localparam MP64_CORE_ID_BITS            = 8;        // 8-bit core IDs (0–255)
localparam MP64_NUM_CLUSTERS_DEFAULT    = 3;
localparam MP64_MICRO_PER_CLUSTER       = 4;
localparam TACC_CALLER_BITS             = 5;        // 5-bit owner ID; 31 means none
localparam TACC_EPOCH_BITS              = 8;        // reset/cancellation generation
// Derived (at default counts):
//   NUM_MICRO_CORES = NUM_CLUSTERS × MICRO_PER_CLUSTER = 12
//   NUM_ALL_CORES   = NUM_CORES + NUM_MICRO_CORES = 16
//   NUM_BUS_PORTS   = NUM_CORES + NUM_CLUSTERS + NIC + DISK + WOTS = 10

// Cluster scratchpad
localparam MP64_CLUSTER_SPAD_BYTES = 1024;          // 1 KiB per cluster
localparam MP64_CLUSTER_SPAD_DEPTH = 128;           // 128 × 64-bit words
// Scratchpad address detection: addr[63:32] == SPAD_HI
localparam [31:0] MP64_SPAD_HI = 32'hFFFF_FE00;

// Per-core stack region layout (within 1 MiB Bank 0)
//   Core 0: 0xF0000–0xFFFFF (boot core)
//   Core 1: 0xE0000–0xEFFFF
//   Core 2: 0xD0000–0xDFFFF
//   Core 3: 0xC0000–0xCFFFF
localparam MP64_CORE_STACK_SIZE = 65536;            // 64 KiB per major core
localparam [19:0] MP64_CORE0_STACK_TOP = 20'hFFFFF;
localparam [19:0] MP64_CORE1_STACK_TOP = 20'hEFFFF;
localparam [19:0] MP64_CORE2_STACK_TOP = 20'hDFFFF;
localparam [19:0] MP64_CORE3_STACK_TOP = 20'hCFFFF;

// ============================================================================
// §2 — ISA Instruction Families (upper nibble of opcode byte)
// ============================================================================
localparam [3:0] FAM_SYS    = 4'h0;
localparam [3:0] FAM_INC    = 4'h1;
localparam [3:0] FAM_DEC    = 4'h2;
localparam [3:0] FAM_BR     = 4'h3;
localparam [3:0] FAM_LBR    = 4'h4;
localparam [3:0] FAM_MEM    = 4'h5;
localparam [3:0] FAM_IMM    = 4'h6;
localparam [3:0] FAM_ALU    = 4'h7;
localparam [3:0] FAM_MEMALU = 4'h8;
localparam [3:0] FAM_IO     = 4'h9;
localparam [3:0] FAM_SEP    = 4'hA;
localparam [3:0] FAM_SEX    = 4'hB;
localparam [3:0] FAM_MULDIV = 4'hC;
localparam [3:0] FAM_CSR    = 4'hD;
localparam [3:0] FAM_MEX    = 4'hE;
localparam [3:0] FAM_EXT    = 4'hF;

// EXT prefix modifier values
localparam [3:0] EXT_IMM64  = 4'd0;     // 64-bit immediate follows
localparam [3:0] EXT_REX_S  = 4'd1;     // REX: Rs[4] = 1
localparam [3:0] EXT_REX_D  = 4'd2;     // REX: Rd[4] = 1
localparam [3:0] EXT_REX_DS = 4'd3;     // REX: Rs[4]=1, Rd[4]=1
localparam [3:0] EXT_REX_N  = 4'd4;     // REX: nib[4] = 1
localparam [3:0] EXT_REX_NS = 4'd5;     // REX: nib[4]=1, Rs[4]=1
localparam [3:0] EXT_SKIP   = 4'd6;     // Conditional skip
localparam [3:0] EXT_IO8    = 4'd7;     // 8-bit byte mode for FAM_IO (OUT.B/INP.B)
localparam [3:0] EXT_ETALU  = 4'd8;     // Extended tile ALU
localparam [3:0] EXT_STRING = 4'd9;     // EXT.STRING Forth string engine
localparam [3:0] EXT_DICT   = 4'hA;     // EXT.DICT Forth dictionary engine
localparam [3:0] EXT_CRYPTO = 4'hB;     // EXT.CRYPTO per-core crypto ISA
localparam [3:0] EXT_FP     = 4'hC;     // EXT.FP scalar floating-point engine

// ============================================================================
// §3 — ALU & CPU FSM Shared Encodings
// ============================================================================

// --- CPU FSM states (5-bit) ---
localparam [4:0] CPU_FETCH      = 5'd0;
localparam [4:0] CPU_DECODE     = 5'd1;
localparam [4:0] CPU_EXECUTE    = 5'd2;
localparam [4:0] CPU_MEM_READ   = 5'd3;
localparam [4:0] CPU_MEM_WRITE  = 5'd4;
localparam [4:0] CPU_MEX_WAIT   = 5'd5;  // major core only
localparam [4:0] CPU_IRQ        = 5'd6;
localparam [4:0] CPU_HALT       = 5'd7;
localparam [4:0] CPU_FETCH_MORE = 5'd8;
localparam [4:0] CPU_MULDIV     = 5'd9;  // major core only
localparam [4:0] CPU_MEM_READ2  = 5'd10; // RTI flags pop
localparam [4:0] CPU_IRQ_PUSH   = 5'd11; // push flags in IRQ sequence
localparam [4:0] CPU_IRQ_LOAD   = 5'd12; // load IVT vector from memory
localparam [4:0] CPU_MEMALU_RD  = 5'd13; // MEMALU: reading M(R(X))
localparam [4:0] CPU_STRING     = 5'd14; // EXT.STRING engine stall
localparam [4:0] CPU_SKIP       = 5'd15; // SKIP: fetch next for length
localparam [4:0] CPU_DICT       = 5'd16; // EXT.DICT engine stall
localparam [4:0] CPU_CRYPTO     = 5'd17; // EXT.CRYPTO stall (multi-cycle ops)
localparam [4:0] CPU_SHA_LOAD   = 5'd18; // SHA-2: loading W from tile memory
localparam [4:0] CPU_SHA_WAIT   = 5'd19; // SHA-2: waiting for compression engine
localparam [4:0] CPU_GF_WAIT    = 5'd20; // Field ALU: waiting for GF engine
localparam [4:0] CPU_CSR_WAIT   = 5'd21; // acknowledged accelerator CSR access
localparam [4:0] CPU_TILE_CSR_WAIT = 5'd22; // acknowledged shared-engine CSR
localparam [4:0] CPU_FPU        = 5'd25; // EXT.FP: waiting for the FP unit

// --- ALU operation codes (4-bit) ---
localparam [3:0] ALU_ADD = 4'd0;
localparam [3:0] ALU_SUB = 4'd1;
localparam [3:0] ALU_AND = 4'd2;
localparam [3:0] ALU_OR  = 4'd3;
localparam [3:0] ALU_XOR = 4'd4;
localparam [3:0] ALU_MOV = 4'd5;
localparam [3:0] ALU_NOT = 4'd6;
localparam [3:0] ALU_NEG = 4'd7;
localparam [3:0] ALU_SHL = 4'd8;
localparam [3:0] ALU_SHR = 4'd9;
localparam [3:0] ALU_SAR = 4'd10;
localparam [3:0] ALU_CMP = 4'd11;
localparam [3:0] ALU_ADC = 4'd12;
localparam [3:0] ALU_SBB = 4'd13;
localparam [3:0] ALU_ROL = 4'd14;
localparam [3:0] ALU_ROR = 4'd15;

// --- Bitfield ALU operation codes (3-bit, MULDIV sub 0x8–0xF) ---
localparam [2:0] BF_POPCNT = 3'd0;
localparam [2:0] BF_CLZ    = 3'd1;
localparam [2:0] BF_CTZ    = 3'd2;
localparam [2:0] BF_BITREV = 3'd3;
localparam [2:0] BF_BEXT   = 3'd4;   // Tier 2
localparam [2:0] BF_BDEP   = 3'd5;   // Tier 2
localparam [2:0] BF_RORI   = 3'd6;   // Tier 2
localparam [2:0] BF_BSWAP  = 3'd7;   // Tier 2

// --- EXT.CRYPTO CRC sub-op codes (within CRC unit, sub_op[3:0]) ---
localparam [3:0] ISA_CRC_INIT  = 4'd0;
localparam [3:0] ISA_CRC_B     = 4'd1;
localparam [3:0] ISA_CRC_Q     = 4'd2;
localparam [3:0] ISA_CRC_FIN   = 4'd3;
localparam [3:0] ISA_CRC_MODEX = 4'd4;   // CRC.MODE (name avoids collision)
localparam [3:0] ISA_CRC_SEED   = 4'd5;  // Load mode-width accumulator from Rs
localparam [3:0] ISA_CRC_FINRAW = 4'd6;  // Publish raw accumulator and release

// --- EXT.CRYPTO SHA-2 sub-op codes (within SHA unit, sub_op[3:0]) ---
localparam [3:0] ISA_SHA_INIT  = 4'd0;   // SHA.INIT imm8
localparam [3:0] ISA_SHA_ROUND = 4'd1;   // SHA.ROUND
localparam [3:0] ISA_SHA_PAD   = 4'd2;   // SHA.PAD
localparam [3:0] ISA_SHA_DIN   = 4'd3;   // SHA.DIN Rd, Rs
localparam [3:0] ISA_SHA_DOUT  = 4'd4;   // SHA.DOUT Rd, Rs
localparam [3:0] ISA_SHA_FINAL = 4'd5;   // SHA.FINAL
localparam [3:0] ISA_SHA_RELEASE = 4'd6; // SHA.RELEASE

// --- EXT.CRYPTO CSR addresses ---
localparam [7:0] CSR_CRC_ACC  = 8'h80;
localparam [7:0] CSR_CRC_MODE = 8'h81;
localparam [7:0] CSR_SHA_MODE      = 8'h82;  // 2-bit: 0=SHA-256, 1=SHA-384, 2=SHA-512
localparam [7:0] CSR_SHA_MSGLEN    = 8'h83;  // Message length in bits (low 64)
localparam [7:0] CSR_SHA_MSGLEN_HI = 8'h84;  // Message length in bits (high 64)

// --- Post-action codes (multi-cycle ops) ---
localparam [2:0] POST_NONE     = 3'd0;
localparam [2:0] POST_RTI_POP2 = 3'd1;  // after popping PC, pop flags
localparam [2:0] POST_IRQ_VEC  = 3'd2;  // after pushing, load IVT vector
localparam [2:0] POST_SHA_DIN  = 3'd3;  // after SHA.DIN's byte store, advance R0

// ============================================================================
// §4 — Tile Engine (MEX) Encodings
// ============================================================================

// MEX sub-operation (bits [3:2] of MEX opcode)
localparam [1:0] MEX_TALU = 2'b00;
localparam [1:0] MEX_TMUL = 2'b01;
localparam [1:0] MEX_TRED = 2'b10;
localparam [1:0] MEX_TSYS = 2'b11;

// MEX completion fault codes
localparam [2:0] MEX_FAULT_NONE    = 3'd0;
localparam [2:0] MEX_FAULT_ILLEGAL = 3'd1;
localparam [2:0] MEX_FAULT_ALIGN   = 3'd2;
localparam [2:0] MEX_FAULT_BUS     = 3'd3;
localparam [2:0] MEX_FAULT_PRIV    = 3'd4;

// TALU functions (bits [2:0])
localparam [2:0] TALU_ADD = 3'd0;
localparam [2:0] TALU_SUB = 3'd1;
localparam [2:0] TALU_AND = 3'd2;
localparam [2:0] TALU_OR  = 3'd3;
localparam [2:0] TALU_XOR = 3'd4;
localparam [2:0] TALU_MIN = 3'd5;
localparam [2:0] TALU_MAX = 3'd6;
localparam [2:0] TALU_ABS = 3'd7;

// Extended TALU (via EXT_ETALU modifier)
localparam [2:0] ETALU_VSHR = 3'd0;
localparam [2:0] ETALU_VSHL = 3'd1;
localparam [2:0] ETALU_VSEL = 3'd2;
localparam [2:0] ETALU_VCLZ = 3'd3;
localparam [2:0] ETALU_TDIV = 3'd4;   // docs/floating-point.md §6.1
localparam [2:0] ETALU_TSQRT = 3'd5;  // §6.2
localparam [2:0] ETALU_TCVT = 3'd6;   // §6.3
localparam [2:0] ETALU_TCMP = 3'd7;   // §6.5

// TMUL functions
localparam [2:0] TMUL_MUL    = 3'd0;
localparam [2:0] TMUL_DOT    = 3'd1;
localparam [2:0] TMUL_WMUL   = 3'd2;
localparam [2:0] TMUL_MAC    = 3'd3;
localparam [2:0] TMUL_FMA    = 3'd4;
localparam [2:0] TMUL_DOTACC = 3'd5;
localparam [2:0] TMUL_TAMAC  = 3'd6;

// TRED functions
localparam [2:0] TRED_SUM    = 3'd0;
localparam [2:0] TRED_MIN    = 3'd1;
localparam [2:0] TRED_MAX    = 3'd2;
localparam [2:0] TRED_POPC   = 3'd3;
localparam [2:0] TRED_L1     = 3'd4;
localparam [2:0] TRED_SUMSQ  = 3'd5;
localparam [2:0] TRED_MINIDX = 3'd6;
localparam [2:0] TRED_MAXIDX = 3'd7;

// TSYS functions
localparam [2:0] TSYS_TRANS   = 3'd0;  // 8×8 byte transpose
localparam [2:0] TSYS_SHUFFLE = 3'd1;  // Permute lanes by index tile
localparam [2:0] TSYS_MOVBANK = 3'd2;  // Tile copy
localparam [2:0] TSYS_LOADC   = 3'd3;  // Load from cursor
localparam [2:0] TSYS_ZERO    = 3'd4;  // Zero tile
localparam [2:0] TSYS_PACK    = 3'd5;  // Pack (narrow)
localparam [2:0] TSYS_UNPACK  = 3'd6;  // Unpack (widen)
localparam [2:0] TSYS_RROT    = 3'd7;  // Row/col rotate or mirror

// Extended TSYS (via EXT_ETALU modifier)
localparam [2:0] ETSYS_LOAD2D  = 3'd0;  // Strided 2D tile gather
localparam [2:0] ETSYS_STORE2D = 3'd1;  // Strided 2D tile scatter
localparam [2:0] ETSYS_TACC_TRY     = 3'd2;
localparam [2:0] ETSYS_TACC_CLEAR   = 3'd3;
localparam [2:0] ETSYS_TACC_LOAD    = 3'd4;
localparam [2:0] ETSYS_TACC_STORE   = 3'd5;
localparam [2:0] ETSYS_TACC_RELEASE = 3'd6;
localparam [2:0] ETSYS_TACC_RESERVED = 3'd7;

// TMODE CSR bit positions.  TMODE is eight bits wide: writes keep [6:0] and
// bit 7 and every higher bit read as zero.  TCTRL keeps ACC_ACC [0] and
// ACC_ZERO [1].
localparam TMODE_BIT_SIGNED   = 4;
localparam TMODE_BIT_SATURATE = 5;
localparam TMODE_BIT_ROUNDING = 6;
localparam [63:0] TMODE_WRITE_MASK = 64'h7F;
localparam [63:0] TCTRL_WRITE_MASK = 64'h03;

// TACC_STATUS CSR bit and field positions
localparam TACC_STATUS_BIT_CLAIMED       = 0;
localparam TACC_STATUS_BIT_MINE          = 1;
localparam TACC_STATUS_BIT_VALID         = 2;
localparam TACC_STATUS_BIT_DIRTY         = 3;
localparam TACC_STATUS_BIT_BUSY          = 4;
localparam TACC_STATUS_FORMAT_EW_LSB     = 5;
localparam TACC_STATUS_FORMAT_EW_MSB     = 8;
localparam TACC_STATUS_BIT_FORMAT_SIGNED = 9;
localparam TACC_STATUS_BIT_FORCE_PENDING = 10;
localparam TACC_STATUS_OWNER_LSB         = 16;
localparam TACC_STATUS_OWNER_MSB         = 20;
localparam [TACC_CALLER_BITS-1:0] TACC_OWNER_NONE = 5'd31;

// TMODE element width encoding (bits [3:0]); codes 8-15 are reserved.
localparam [3:0] TMODE_8    = 4'd0;  // 64 × 8-bit lanes
localparam [3:0] TMODE_16   = 4'd1;  // 32 × 16-bit lanes
localparam [3:0] TMODE_32   = 4'd2;  // 16 × 32-bit lanes
localparam [3:0] TMODE_64   = 4'd3;  //  8 × 64-bit lanes
localparam [3:0] TMODE_FP16 = 4'd4;  // 32 × FP16 lanes
localparam [3:0] TMODE_BF16 = 4'd5;  // 32 × BF16 lanes
localparam [3:0] TMODE_FP32 = 4'd6;  // 16 × FP32 lanes
localparam [3:0] TMODE_FP64 = 4'd7;  //  8 × FP64 lanes

// ============================================================================
// §5 — CSR Address Map
// ============================================================================

// Core control CSRs
localparam [7:0] CSR_FLAGS     = 8'h00;  // [S I G P V N C Z]
localparam [7:0] CSR_PSEL      = 8'h01;  // PC selector
localparam [7:0] CSR_XSEL      = 8'h02;  // X register selector
localparam [7:0] CSR_SPSEL     = 8'h03;  // SP selector
localparam [7:0] CSR_IVTBASE   = 8'h04;  // IVT base address
localparam [7:0] CSR_D         = 8'h05;  // Legacy 1802 D (8-bit)
localparam [7:0] CSR_DF        = 8'h06;  // Legacy 1802 DF (carry alias)
localparam [7:0] CSR_QREG      = 8'h07;  // Legacy 1802 Q flip-flop
localparam [7:0] CSR_TREG      = 8'h08;  // Legacy 1802 T (saved X|P)
localparam [7:0] CSR_IE        = 8'h09;  // Interrupt enable
localparam [7:0] CSR_PRIV      = 8'h0A;  // 0=supervisor, 1=user
localparam [7:0] CSR_MPU_BASE  = 8'h0B;  // MPU lower bound
localparam [7:0] CSR_MPU_LIMIT = 8'h0C;  // MPU upper bound
localparam [7:0] CSR_FPCSR     = 8'h0D;  // Scalar FP rounding mode and flags

// Tile engine CSRs
localparam [7:0] CSR_SB        = 8'h10;  // Tile bank
localparam [7:0] CSR_SR        = 8'h11;  // Tile cursor row
localparam [7:0] CSR_SC        = 8'h12;  // Tile cursor col
localparam [7:0] CSR_SW        = 8'h13;  // Tile cursor stride
localparam [7:0] CSR_TMODE     = 8'h14;
localparam [7:0] CSR_TCTRL     = 8'h15;
localparam [7:0] CSR_TSRC0     = 8'h16;
localparam [7:0] CSR_TSRC1     = 8'h17;
localparam [7:0] CSR_TDST      = 8'h18;
localparam [7:0] CSR_ACC0      = 8'h19;
localparam [7:0] CSR_ACC1      = 8'h1A;
localparam [7:0] CSR_ACC2      = 8'h1B;
localparam [7:0] CSR_ACC3      = 8'h1C;
localparam [7:0] CSR_TACC_STATUS = 8'h1D;
localparam [7:0] CSR_TACC_CTL    = 8'h1E;

// Multi-core CSRs
localparam [7:0] CSR_COREID    = 8'h20;  // RO: core ID
localparam [7:0] CSR_NCORES    = 8'h21;  // RO: total cores
localparam [7:0] CSR_MBOX      = 8'h22;  // IPI mask / send
localparam [7:0] CSR_IPIACK    = 8'h23;  // Acknowledge IPI
localparam [7:0] CSR_IVEC_ID   = 8'h24;  // Current IRQ vector ID
localparam [7:0] CSR_TRAP_ADDR = 8'h25;  // Faulting address
localparam [7:0] CSR_WAKE_MS    = 8'h26;  // RTC uptime (ms) at which IDL ends
localparam [7:0] CSR_DS_FLOOR   = 8'h27;  // Data-stack lower bound (inclusive)
localparam [7:0] CSR_DS_TOP     = 8'h28;  // Data-stack upper bound (inclusive)
localparam [7:0] CSR_RS_FLOOR   = 8'h29;  // Return-stack lower bound (inclusive)
localparam [7:0] CSR_RS_TOP     = 8'h2A;  // Return-stack upper bound (inclusive)
localparam [7:0] CSR_STK_STATUS = 8'h2B;  // RO: [4]=ACTIVE, [3:0]=last cause
localparam [7:0] CSR_DSSEL      = 8'h2C;  // Data-stack register selector (5-bit, reset 14)

// Memory size / CPU ID
localparam [7:0] CSR_MEGAPAD_SZ = 8'h30;
localparam [7:0] CSR_CPUID      = 8'h31;

// Strided / 2D tile addressing CSRs
localparam [7:0] CSR_TSTRIDE_R = 8'h40;
localparam [7:0] CSR_TSTRIDE_C = 8'h41;
localparam [7:0] CSR_TTILE_H   = 8'h42;
localparam [7:0] CSR_TTILE_W   = 8'h43;

// DMA CSRs
localparam [7:0] CSR_DMA_RING_BASE = 8'h50;
localparam [7:0] CSR_DMA_RING_SIZE = 8'h51;
localparam [7:0] CSR_DMA_HEAD      = 8'h52;
localparam [7:0] CSR_DMA_TAIL      = 8'h53;
localparam [7:0] CSR_DMA_STATUS    = 8'h54;
localparam [7:0] CSR_DMA_CTRL      = 8'h55;

// QoS CSRs
localparam [7:0] CSR_QOS_WEIGHT    = 8'h58;
localparam [7:0] CSR_QOS_BWLIMIT   = 8'h59;
localparam [7:0] CSR_BUS_ERR       = 8'h5A;   // bus-error sticky (W1C per port)

// Memory BIST CSRs
localparam [7:0] CSR_BIST_CMD       = 8'h60;
localparam [7:0] CSR_BIST_STATUS    = 8'h61;
localparam [7:0] CSR_BIST_FAIL_ADDR = 8'h62;
localparam [7:0] CSR_BIST_FAIL_DATA = 8'h63;

// Tile datapath self-test CSRs
localparam [7:0] CSR_TILE_SELFTEST  = 8'h64;
localparam [7:0] CSR_TILE_ST_DETAIL = 8'h65;

// Performance counters
localparam [7:0] CSR_PERF_CYCLES   = 8'h68;
localparam [7:0] CSR_PERF_STALLS   = 8'h69;
localparam [7:0] CSR_PERF_TILEOPS  = 8'h6A;
localparam [7:0] CSR_PERF_EXTMEM   = 8'h6B;
localparam [7:0] CSR_PERF_CTRL     = 8'h6C;

// Cluster-level CSRs
localparam [7:0] CSR_CL_PRIV          = 8'h6D;
localparam [7:0] CSR_CL_MPU_BASE      = 8'h6E;
localparam [7:0] CSR_CL_MPU_LIMIT     = 8'h6F;
localparam [7:0] CSR_CL_IVTBASE       = 8'h73;
localparam [7:0] CSR_BARRIER_ARRIVE   = 8'h74;
localparam [7:0] CSR_BARRIER_STATUS   = 8'h75;

// I-cache CSRs
localparam [7:0] CSR_ICACHE_CTRL   = 8'h70;
localparam [7:0] CSR_ICACHE_HITS   = 8'h71;
localparam [7:0] CSR_ICACHE_MISSES = 8'h72;

// ============================================================================
// §6 — Memory & Address Map
// ============================================================================

// Physical address width
localparam MP64_PHYS_ADDR_BITS = 32;

// Internal memory defaults (overridable as module params)
localparam MP64_BANK_SIZE_DEFAULT  = 1048576;     // 1 MiB per bank
localparam MP64_BANK_ADDR_BITS     = 20;          // log2(1 MiB)
localparam MP64_NUM_MEM_BANKS      = 4;           // 1 system + 3 HBW
localparam MP64_HBW_BANKS          = 3;

// Tile port geometry
localparam MP64_TILE_PORT_WIDTH = 512;
localparam MP64_TILE_ADDR_BITS  = 14;             // log2(16384) rows

// CPU port geometry
localparam MP64_CPU_PORT_WIDTH  = 64;
localparam MP64_CPU_ADDR_BITS   = 17;             // log2(131072) words

// HBW bank base addresses
localparam [31:0] MP64_HBW_BASE_ADDR = 32'hFFD0_0000;
// Bank 1: 0xFFD0_0000 – 0xFFDF_FFFF
// Bank 2: 0xFFE0_0000 – 0xFFEF_FFFF
// Bank 3: 0xFFF0_0000 – 0xFFFF_FFFF

// External memory limit
localparam [31:0] MP64_EXT_MEM_BASE = 32'h0010_0000;
localparam [31:0] MP64_EXT_MEM_MAX = MP64_HBW_BASE_ADDR;
localparam MP64_EXT_BURST_LEN     = 8;            // 8-beat = 64 bytes

// Dedicated framebuffer window.  It is bus-backed by a distinct physical
// allocation even on platforms where external RAM and VRAM share a PHY.
localparam [31:0] MP64_VRAM_BASE_ADDR = 32'hFF00_0000;
localparam [31:0] MP64_VRAM_DEFAULT_SIZE = 32'h0040_0000;

// Chiplet windows (docs/chiplet-link.md section 3): port p's window starts at
// MP64_CHIPLET_WINDOW_BASE + p * 2^W, W the SoC's CHIPLET_WINDOW_BITS, and the
// chiplet's own address a appears at the window's base plus a.
localparam [63:0] MP64_CHIPLET_WINDOW_BASE = 64'h0100_0000_0000_0000;

// MMIO
localparam [63:0] MP64_MMIO_BASE = 64'hFFFF_FF00_0000_0000;
localparam [31:0] MP64_MMIO_HI   = 32'hFFFF_FF00;

// ============================================================================
// §7 — MMIO Peripheral Offsets & Register Maps
// ============================================================================

// Peripheral base offsets (low 12 bits from MMIO_BASE)
localparam [11:0] UART_BASE       = 12'h000;
localparam [11:0] TIMER_BASE      = 12'h100;
localparam [11:0] DISK_BASE       = 12'h200;
localparam [11:0] SYSINFO_BASE    = 12'h300;
localparam [11:0] NIC_BASE        = 12'h400;
localparam [11:0] MBOX_BASE       = 12'h500;
localparam [11:0] SPINLOCK_BASE   = 12'h600;
localparam [11:0] AES_BASE        = 12'h700;
localparam [11:0] SHA_BASE        = 12'h780;
// CRC_BASE removed — CRC is now ISA-only (cluster-shared)
localparam [11:0] QOS_BASE        = 12'h7E0;
localparam [11:0] FIELD_ALU_BASE  = 12'h840;
localparam [11:0] NTT_BASE        = 12'h8C0;
localparam [11:0] KEM_BASE        = 12'h900;
localparam [11:0] TRNG_BASE       = 12'h800;
localparam [11:0] FB_BASE         = 12'hA00;
localparam [11:0] CHIPLET_BASE    = 12'hE00;  // chiplet ports

// --- UART registers ---
localparam [3:0] UART_TX      = 4'h0;
localparam [3:0] UART_RX      = 4'h1;
localparam [3:0] UART_STATUS  = 4'h2;
localparam [3:0] UART_CONTROL = 4'h3;
localparam [3:0] UART_CAPS    = 4'h7;
localparam [7:0] UART_CAP_TX_RING_BATCH = 8'h01;

// --- Timer registers ---
localparam [3:0] TIMER_COUNT  = 4'h0;
localparam [3:0] TIMER_CMP    = 4'h4;
localparam [3:0] TIMER_CTRL   = 4'h8;
localparam [3:0] TIMER_STATUS = 4'h9;

// --- RTC registers ---
localparam [4:0] RTC_UPTIME  = 5'h00;
localparam [4:0] RTC_EPOCH   = 5'h08;
localparam [4:0] RTC_SEC     = 5'h10;
localparam [4:0] RTC_MIN     = 5'h11;
localparam [4:0] RTC_HOUR    = 5'h12;
localparam [4:0] RTC_DAY     = 5'h13;
localparam [4:0] RTC_MON     = 5'h14;
localparam [4:0] RTC_YEAR_LO = 5'h15;
localparam [4:0] RTC_YEAR_HI = 5'h16;
localparam [4:0] RTC_DOW     = 5'h17;
localparam [4:0] RTC_CTRL    = 5'h18;
localparam [4:0] RTC_STATUS  = 5'h19;
localparam [4:0] RTC_ALARM_S = 5'h1A;
localparam [4:0] RTC_ALARM_M = 5'h1B;
localparam [4:0] RTC_ALARM_H = 5'h1C;
localparam [4:0] RTC_EPOCH_STAT = 5'h1D;

// --- Disk registers (6-bit offsets include guarded generation submission) ---
localparam [5:0] DISK_CMD      = 6'h00;
localparam [5:0] DISK_STATUS   = 6'h01;
localparam [5:0] DISK_SECTOR   = 6'h02;
localparam [5:0] DISK_DMA      = 6'h06;
localparam [5:0] DISK_SECN     = 6'h0E;
localparam [5:0] DISK_DATA     = 6'h0F;
localparam [5:0] DISK_DMA_PUSH = 6'h10;
localparam [5:0] DISK_TOTAL    = 6'h11;  // +0x11..+0x14, u32 LE sectors
localparam [5:0] DISK_RESULT   = 6'h15;
localparam [5:0] DISK_COMPLETE = 6'h16;  // +0x16..+0x19, u32 LE
localparam [5:0] DISK_MEDIA_GEN= 6'h1A;  // +0x1A..+0x1D, u32 LE
localparam [5:0] DISK_CAPS     = 6'h1E;
localparam [5:0] DISK_TRANSFERRED = 6'h1F;
localparam [5:0] DISK_EXPECTED_MEDIA_GEN = 6'h20; // +0x20..+0x23, u32 LE
localparam [5:0] DISK_GUARDED_CMD = 6'h24;

localparam [7:0] DISK_CAP_GEN_GUARD = 8'h40;

// Disk commands
localparam [7:0] DISK_CMD_READ   = 8'h01;
localparam [7:0] DISK_CMD_WRITE  = 8'h02;
localparam [7:0] DISK_CMD_STATUS = 8'h03;
localparam [7:0] DISK_CMD_RESET  = 8'h04;
localparam [7:0] DISK_CMD_FLUSH  = 8'hFF;

// Disk RESULT low seven bits.  RESULT[7] reports a partial transfer.
localparam [6:0] DISK_RES_OK               = 7'h00;
localparam [6:0] DISK_RES_NO_MEDIA         = 7'h01;
localparam [6:0] DISK_RES_UNSUPPORTED      = 7'h02;
localparam [6:0] DISK_RES_INVALID_COUNT    = 7'h03;
localparam [6:0] DISK_RES_LBA_RANGE        = 7'h04;
localparam [6:0] DISK_RES_ADDRESS_OVERFLOW = 7'h05;
localparam [6:0] DISK_RES_DMA_INVALID      = 7'h06;
localparam [6:0] DISK_RES_DMA_FAILURE      = 7'h07;
localparam [6:0] DISK_RES_WRITE_PROTECTED  = 7'h08;
localparam [6:0] DISK_RES_MEDIA_FAILURE    = 7'h09;
localparam [6:0] DISK_RES_TIMEOUT          = 7'h0A;
localparam [6:0] DISK_RES_MEDIA_REMOVED    = 7'h0B;
localparam [6:0] DISK_RES_RESET_ABORTED    = 7'h0C;
localparam [6:0] DISK_RES_FLUSH_FAILURE    = 7'h0D;
localparam [6:0] DISK_RES_INTERNAL         = 7'h0E;

// --- NIC registers ---
localparam [3:0] NIC_CMD      = 4'h0;
localparam [3:0] NIC_STATUS   = 4'h1;
localparam [3:0] NIC_DMA      = 4'h2;
localparam [3:0] NIC_FRAMELEN = 4'hA;
localparam [3:0] NIC_IRQCTRL  = 4'hC;
localparam [3:0] NIC_IRQSTAT  = 4'hD;

// --- Mailbox registers ---
localparam [3:0] MBOX_DATA_LO = 4'h0;
localparam [3:0] MBOX_DATA_HI = 4'h4;
localparam [3:0] MBOX_SEND    = 4'h8;
localparam [3:0] MBOX_STATUS  = 4'h9;
localparam [3:0] MBOX_ACK     = 4'hA;

// --- Hardware spinlocks ---
localparam MP64_NUM_SPINLOCKS  = 16;
localparam [3:0] SLOCK_ACQUIRE = 4'h0;
localparam [3:0] SLOCK_RELEASE = 4'h1;

// ============================================================================
// §8 — Bus Protocol
// ============================================================================

localparam [1:0] BUS_BYTE  = 2'd0;
localparam [1:0] BUS_HALF  = 2'd1;
localparam [1:0] BUS_WORD  = 2'd2;
localparam [1:0] BUS_DWORD = 2'd3;

// Terminal main-bus response classification.  Response data and this code are
// valid together with the per-port READY pulse.  A requester observes ACCEPT
// separately when the arbiter first captures its stable request payload.
localparam [1:0] BUS_RESP_OK           = 2'd0;
localparam [1:0] BUS_RESP_TARGET_FAULT = 2'd1;
localparam [1:0] BUS_RESP_MEM_TIMEOUT  = 2'd2;
localparam [1:0] BUS_RESP_PROTOCOL     = 2'd3;

// ============================================================================
// §9 — Interrupt Vectors
// ============================================================================

localparam [2:0] IRQ_RESET  = 3'd0;
localparam [2:0] IRQ_NMI    = 3'd1;
localparam [2:0] IRQ_ILLOP  = 3'd2;
localparam [2:0] IRQ_ALIGN  = 3'd3;
localparam [2:0] IRQ_DIVZ   = 3'd4;
localparam [2:0] IRQ_BUS    = 3'd5;
localparam [2:0] IRQ_SWTRAP = 3'd6;
localparam [2:0] IRQ_TIMER  = 3'd7;

localparam [7:0] IRQX_ILLEGAL_OP = 8'd2;
localparam [7:0] IRQX_ALIGN      = 8'd3;
localparam [7:0] IRQX_DIV_ZERO   = 8'd4;
localparam [7:0] IRQX_BUS        = 8'd5;    // bus-error timeout trap
localparam [7:0] IRQX_SW_TRAP    = 8'd6;

localparam [3:0] IRQX_IPI   = 4'd8;
localparam [3:0] IRQX_UART  = 4'd9;
localparam [3:0] IRQX_NIC         = 4'd10;
localparam [7:0] IRQX_STACK_FAULT = 8'd11;
localparam [3:0] IRQX_AES         = 4'd12;
localparam [3:0] IRQX_SHA   = 4'd13;
localparam [3:0] IRQX_DMA   = 4'd14;
localparam [7:0] IRQX_PRIV  = 8'd15;

localparam [1:0] IRQ_ROUTE_DEFAULT = 2'd0;

// ============================================================================
// §10 — Crypto & Accelerator Register Maps
// ============================================================================

// --- AES-256-GCM ---
localparam [6:0] AES_KEY0     = 7'h00;
localparam [6:0] AES_IV0      = 7'h20;
localparam [6:0] AES_AAD_LEN  = 7'h30;
localparam [6:0] AES_DATA_LEN = 7'h34;
localparam [6:0] AES_CMD      = 7'h38;
localparam [6:0] AES_STATUS   = 7'h39;
localparam [6:0] AES_DIN      = 7'h40;
localparam [6:0] AES_DOUT     = 7'h50;
localparam [6:0] AES_TAG0     = 7'h60;

// --- SHA-3 ---
localparam [5:0] SHA_CMD      = 6'h00;
localparam [5:0] SHA_STATUS   = 6'h01;
localparam [5:0] SHA_DIN      = 6'h10;
localparam [5:0] SHA_DOUT     = 6'h20;
localparam [5:0] SHA_RATE     = 6'h28;
localparam [5:0] SHA_CTRL     = 6'h29;

// --- CRC ---
localparam [4:0] CRC_POLY     = 5'h00;
localparam [4:0] CRC_INIT     = 5'h04;
localparam [4:0] CRC_DIN      = 5'h08;
localparam [4:0] CRC_RESULT   = 5'h10;
localparam [4:0] CRC_CTRL     = 5'h18;

// --- Field ALU (GF(2^255-19)) ---
localparam [5:0] FALU_OPERAND_A0 = 6'h00;
localparam [5:0] FALU_OPERAND_A1 = 6'h08;
localparam [5:0] FALU_OPERAND_A2 = 6'h10;
localparam [5:0] FALU_OPERAND_A3 = 6'h18;
localparam [5:0] FALU_OPERAND_B0 = 6'h20;
localparam [5:0] FALU_OPERAND_B1 = 6'h28;
localparam [5:0] FALU_OPERAND_B2 = 6'h30;
localparam [5:0] FALU_OPERAND_B3 = 6'h38;
localparam [5:0] FALU_CMD        = 6'h3F;
localparam [5:0] FALU_STATUS     = 6'h00;
localparam [5:0] FALU_RESULT0    = 6'h08;
localparam [5:0] FALU_RESULT1    = 6'h10;
localparam [5:0] FALU_RESULT2    = 6'h18;
localparam [5:0] FALU_RESULT3    = 6'h20;

// --- NTT (256-point) ---
localparam [5:0] NTT_CMD    = 6'h00;
localparam [5:0] NTT_Q      = 6'h08;
localparam [5:0] NTT_IDX    = 6'h10;
localparam [5:0] NTT_LOAD_A = 6'h18;
localparam [5:0] NTT_LOAD_B = 6'h20;
localparam [5:0] NTT_STATUS = 6'h00;
localparam [5:0] NTT_RESULT = 6'h20;

// --- ML-KEM-512 ---
localparam [5:0] KEM_CMD      = 6'h00;
localparam [5:0] KEM_BUF_SEL  = 6'h08;
localparam [5:0] KEM_DIN      = 6'h10;
localparam [5:0] KEM_IDX_SET  = 6'h18;
localparam [5:0] KEM_STATUS   = 6'h00;
localparam [5:0] KEM_DOUT     = 6'h10;
localparam [5:0] KEM_BUF_SIZE = 6'h18;
localparam [5:0] KEM_IDX      = 6'h20;

// ============================================================================
// §11 — Utility Functions (included inside module bodies)
// ============================================================================
// NOTE: Functions cannot be in a `include header at file scope in
// Verilog-2001.  These are placed here so that modules including this
// package get them automatically.  They MUST be `included inside the
// module body.
//
// Condition code evaluator — used by BR/LBR/SKIP
//
//   cond[3:0]:
//     0 AL   1 EQ   2 NE   3 CS   4 CC   5 MI   6 PL   7 VS
//     8 VC   9 GT   A LE   B BQ   C BNQ  D SAT  E EF   F NV
//

// To use: `include "mp64_pkg.vh" at file scope, then
// `include "mp64_cpu_funcs.vh" inside the module body.
// (Verilog-2001 does not allow functions outside modules.)

`endif // MP64_PKG_VH
