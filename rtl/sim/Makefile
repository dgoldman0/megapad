# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
# ============================================================================
# rtl/sim/Makefile — Full portable RTL testbench runner
# ============================================================================

IVERILOG ?= iverilog
VVP      ?= vvp
VERILATOR ?= verilator
IVFLAGS  ?= -g2012

# Common include path
INC = -I../pkg
CPU_FUNCS_DEP = ../pkg/mp64_cpu_funcs.vh

# Source directories
PRIM   = ../prim
SOC    = ../soc
PLAT   = ../platform/sim
BUS    = ../bus
MEM    = ../mem
CORE   = ../core
PERIPH = ../periph
CRYPTO = ../crypto
GPU    = ../gpu

# Primitive sources (shared)
PRIM_SRC = $(PRIM)/mp64_sram_sp.v \
           $(PRIM)/mp64_sram_dp.v \
           $(PRIM)/mp64_rom.v \
           $(PRIM)/mp64_clkgate.v \
           $(PRIM)/mp64_rst_sync.v \
           $(PRIM)/mp64_mul.v \
           $(PRIM)/mp64_pll.v

# The tile engine's floating-point datapath: FP16/BF16 lanes, the FMA
# units, the shared rounder, the divide/square-root units, and the exact
# reduction helpers.
TILE_FP_SRC = $(CORE)/mp64_fp_half.v $(CORE)/mp64_fma.v \
              $(CORE)/mp64_fp_round.v $(CORE)/mp64_fp_divsqrt.v \
              $(CORE)/mp64_fp_exact.v

# Scalar FP unit and the FMA datapath and rounder it shares with the tile
# engine; every full-core bench compiles it.
FPU_SRC = $(CORE)/mp64_fpu.v $(CORE)/mp64_fp_divsqrt.v $(CORE)/mp64_fma.v \
          $(CORE)/mp64_fp_round.v

# Core sources (Phase 3)
CORE_SRC = $(CORE)/mp64_alu.v \
           $(CORE)/mp64_bitfield.v \
           $(CORE)/mp64_icache.v \
           $(CORE)/mp64_cpu.v \
           $(CORE)/mp64_string.v \
           $(CORE)/mp64_dict.v \
           $(CORE)/mp64_cpu_micro.v \
           $(CORE)/mp64_cluster.v \
           $(CRYPTO)/mp64_crc_isa.v \
           $(CRYPTO)/mp64_sha2_isa.v \
           $(CRYPTO)/mp64_field_alu_isa.v

# Shared full-SoC source set for integration elaboration and benches.
SOC_ELAB_SRC = $(wildcard $(SOC)/*.v $(BUS)/*.v $(MEM)/*.v $(CORE)/*.v \
                            $(PERIPH)/*.v $(CRYPTO)/*.v $(GPU)/*.v $(PRIM)/*.v)

.PHONY: all clean phase1 phase2 phase3 phase4 phase5 \
        sram_sp sram_dp rom clkgate rst_sync platform_sim mul \
        bus_arbiter memory extmem extmem_arb \
        alu bitfield icache cpu_smoke cluster crc_isa sha2_isa field_alu_isa \
        peripherals rtc disk_controller disk_bus_dma disk_lint \
        byte_dma_arbiter byte_dma_arbiter_lint disk_units_dma \
        crypto sha3_keccak wots aes ntt kem nic \
        nic_lint nic_bus mailbox chiplet_port trng tile tile_ext fp_exact fma_unit fpu cpu_fp tacc tacc_cycles \
        tamac_integer_vectors_check tamac_fp_vectors_check tacc_vectors \
        opcodes qos cpu_micro micro_rex_program_check multicore_smoke \
        core_bus_mux tile_port_arbiter \
        tacc_transfer tacc_soc soc_smoke soc_wots soc_tile_icache soc_chiplet \
        port_io64 soc_elaborate

all: phase1 phase2 phase3 phase4 phase5
	@echo ""
	@echo "============================================"
	@echo " All testbenches complete"
	@echo "============================================"

phase1: sram_sp sram_dp rom clkgate rst_sync platform_sim mul
	@echo ""
	@echo "--- Phase 1 complete ---"

phase2: bus_arbiter memory extmem extmem_arb
	@echo ""
	@echo "--- Phase 2 complete ---"

# --- Single-port SRAM ---
sram_sp: tb_sram_sp.vvp
	$(VVP) $<

tb_sram_sp.vvp: tb_sram_sp.v $(PRIM)/mp64_sram_sp.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Dual-port SRAM ---
sram_dp: tb_sram_dp.vvp
	$(VVP) $<

tb_sram_dp.vvp: tb_sram_dp.v $(PRIM)/mp64_sram_dp.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- ROM ---
rom: tb_rom.vvp
	$(VVP) $<

tb_rom.vvp: tb_rom.v $(PRIM)/mp64_rom.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Clock gate ---
clkgate: tb_clkgate.vvp
	$(VVP) $<

tb_clkgate.vvp: tb_clkgate.v $(PRIM)/mp64_clkgate.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Reset synchroniser ---
rst_sync: tb_rst_sync.vvp
	$(VVP) $<

tb_rst_sync.vvp: tb_rst_sync.v $(PRIM)/mp64_rst_sync.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Platform sim (full stack) ---
platform_sim: tb_platform_sim.vvp
	$(VVP) $<

tb_platform_sim.vvp: tb_platform_sim.v $(PLAT)/mp64_platform_sim.v \
                     $(SOC_ELAB_SRC) $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_platform_sim -o $@ \
		tb_platform_sim.v $(PLAT)/mp64_platform_sim.v $(SOC_ELAB_SRC)

# --- 64-bit multiplier ---
mul: tb_mul.vvp
	$(VVP) $<

tb_mul.vvp: tb_mul.v $(PRIM)/mp64_mul.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Clean ---
clean:
	rm -f *.vvp *.vcd

# ==========================================================================
# Phase 2: Bus & Memory
# ==========================================================================

# --- Bus arbiter ---
bus_arbiter: tb_bus_arbiter.vvp tb_bus_arbiter_nine_port.vvp \
	             tb_bus_arbiter_ten_port.vvp
	$(VVP) tb_bus_arbiter.vvp
	$(VVP) tb_bus_arbiter_nine_port.vvp
	$(VVP) tb_bus_arbiter_ten_port.vvp

tb_bus_arbiter.vvp: tb_bus_arbiter.v $(BUS)/mp64_bus.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

tb_bus_arbiter_nine_port.vvp: tb_bus_arbiter_nine_port.v $(BUS)/mp64_bus.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

tb_bus_arbiter_ten_port.vvp: tb_bus_arbiter_ten_port.v $(BUS)/mp64_bus.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Memory subsystem ---
memory: tb_memory.vvp
	$(VVP) $<

tb_memory.vvp: tb_memory.v $(MEM)/mp64_memory.v $(PRIM)/mp64_sram_dp.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- External memory controller ---
extmem: tb_extmem.vvp
	$(VVP) $<

tb_extmem.vvp: tb_extmem.v $(MEM)/mp64_extmem.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- External memory client arbiter (core path and chiplet ports) ---
extmem_arb: tb_extmem_arb.vvp
	$(VVP) $<

tb_extmem_arb.vvp: tb_extmem_arb.v $(MEM)/mp64_extmem_arb.v $(MEM)/mp64_extmem.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# ==========================================================================
# Phase 3: CPU Core, Micro-Core & Cluster
# ==========================================================================

phase3: alu bitfield crc_isa sha2_isa field_alu_isa icache cpu_smoke cluster cpu_micro opcodes string dict
	@echo ""
	@echo "--- Phase 3 complete ---"

# --- ALU ---
alu: tb_alu.vvp
	$(VVP) $<

tb_alu.vvp: tb_alu.v $(CORE)/mp64_alu.v $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Bitfield ALU ---
bitfield: tb_bitfield.vvp
	$(VVP) $<

tb_bitfield.vvp: tb_bitfield.v $(CORE)/mp64_bitfield.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- CRC ISA engine ---
crc_isa: tb_crc_isa.vvp
	$(VVP) $<

tb_crc_isa.vvp: tb_crc_isa.v $(CRYPTO)/mp64_crc_isa.v ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- SHA-2 ISA engine ---
sha2_isa: tb_sha2_isa.vvp
	$(VVP) $<

tb_sha2_isa.vvp: tb_sha2_isa.v $(CRYPTO)/mp64_sha2_isa.v \
                 ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Field ALU ISA engine ---
field_alu_isa: tb_field_alu_isa.vvp
	$(VVP) $<

tb_field_alu_isa.vvp: tb_field_alu_isa.v $(CRYPTO)/mp64_field_alu_isa.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- I-cache ---
icache: tb_icache.vvp
	$(VVP) $<

tb_icache.vvp: tb_icache.v $(CORE)/mp64_icache.v $(PRIM)/mp64_sram_sp.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- CPU smoke test (major core, no I-cache) ---
cpu_smoke: tb_cpu_smoke.vvp
	$(VVP) $<

tb_cpu_smoke.vvp: tb_cpu_smoke.v $(CORE)/mp64_cpu.v $(FPU_SRC) $(CORE)/mp64_string.v \
                  $(CORE)/mp64_dict.v $(CORE)/mp64_alu.v \
                  $(CORE)/mp64_bitfield.v $(CRYPTO)/mp64_crc_isa.v \
                  $(CRYPTO)/mp64_sha2_isa.v \
                  $(CORE)/mp64_icache.v $(PRIM)/mp64_sram_sp.v \
                  $(PRIM)/mp64_sram_dp.v $(PRIM)/mp64_mul.v \
                  $(MEM)/mp64_memory.v ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Full-core EXT.FP program against the Python emulator ---
cpu_fp: cpu_fp_program_check tb_cpu_fp.vvp
	$(VVP) tb_cpu_fp.vvp

cpu_fp_program_check: gen_cpu_fp_program.py cpu_fp_program.hex cpu_fp_expected.hex
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	    python3 gen_cpu_fp_program.py "$$tmp" > /dev/null && \
	    cmp "$$tmp"/cpu_fp_program.hex cpu_fp_program.hex && \
	    cmp "$$tmp"/cpu_fp_expected.hex cpu_fp_expected.hex

tb_cpu_fp.vvp: tb_cpu_fp.v $(CORE)/mp64_cpu.v $(FPU_SRC) $(CORE)/mp64_string.v \
               $(CORE)/mp64_dict.v $(CORE)/mp64_alu.v \
               $(CORE)/mp64_bitfield.v $(CRYPTO)/mp64_crc_isa.v \
               $(CRYPTO)/mp64_sha2_isa.v \
               $(CORE)/mp64_icache.v $(PRIM)/mp64_sram_sp.v \
               $(PRIM)/mp64_sram_dp.v $(PRIM)/mp64_mul.v \
               $(MEM)/mp64_memory.v ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Cluster (4 micro-cores + shared MUL/DIV + shared tile engine) ---
cluster: micro_rex_program_check tb_cluster.vvp
	$(VVP) tb_cluster.vvp

tb_cluster.vvp: tb_cluster.v $(CORE)/mp64_cluster.v $(CORE)/mp64_cpu_micro.v \
                $(CORE)/mp64_fpu.v \
                $(CORE)/mp64_alu.v $(CORE)/mp64_bitfield.v $(PRIM)/mp64_mul.v \
                $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
                $(TILE_FP_SRC) \
                $(CRYPTO)/mp64_crc_isa.v $(CRYPTO)/mp64_sha2_isa.v \
                ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Micro-core standalone ---
cpu_micro: micro_rex_program_check tb_cpu_micro.vvp
	$(VVP) tb_cpu_micro.vvp

# The R16-R31 programs that tb_cpu_micro and tb_cluster run, with the
# emulator's expected state.  The check regenerates them in memory and
# compares them with these files; it runs the emulator's cluster model, so it
# needs the native extension (`make accel` at the repository root).
micro_rex_program_check: gen_micro_rex_program.py micro_rex_program.hex \
                         micro_rex_expected.hex cluster_rex_program.hex \
                         cluster_rex_expected.hex
	python3 gen_micro_rex_program.py --check

tb_cpu_micro.vvp: tb_cpu_micro.v $(CORE)/mp64_cpu_micro.v $(CORE)/mp64_alu.v \
                  $(CORE)/mp64_bitfield.v ../pkg/mp64_pkg.vh \
                  $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Comprehensive opcode tests ---
opcodes: tb_opcodes.vvp
	$(VVP) $<

tb_opcodes.vvp: tb_opcodes.v $(CORE)/mp64_cpu.v $(FPU_SRC) $(CORE)/mp64_string.v \
                $(CORE)/mp64_dict.v $(CORE)/mp64_alu.v \
                $(CORE)/mp64_bitfield.v $(CRYPTO)/mp64_crc_isa.v \
                $(CRYPTO)/mp64_sha2_isa.v \
                $(CORE)/mp64_icache.v $(PRIM)/mp64_sram_sp.v \
                $(PRIM)/mp64_sram_dp.v $(PRIM)/mp64_mul.v \
                $(MEM)/mp64_memory.v ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- EXT.STRING engine (Forth string ops, prefix F9) ---
string: tb_string.vvp
	$(VVP) $<

tb_string.vvp: tb_string.v $(CORE)/mp64_cpu.v $(FPU_SRC) $(CORE)/mp64_string.v \
               $(CORE)/mp64_dict.v $(CORE)/mp64_alu.v \
               $(CORE)/mp64_bitfield.v $(CRYPTO)/mp64_crc_isa.v \
               $(CRYPTO)/mp64_sha2_isa.v \
               $(CORE)/mp64_icache.v \
               $(PRIM)/mp64_sram_sp.v $(PRIM)/mp64_sram_dp.v \
               $(PRIM)/mp64_mul.v $(MEM)/mp64_memory.v $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- EXT.DICT engine (Forth dictionary ops, prefix FA) ---
dict: tb_dict.vvp
	$(VVP) $<

tb_dict.vvp: tb_dict.v $(CORE)/mp64_cpu.v $(FPU_SRC) $(CORE)/mp64_dict.v \
             $(CORE)/mp64_string.v $(CORE)/mp64_alu.v \
             $(CORE)/mp64_bitfield.v $(CRYPTO)/mp64_crc_isa.v \
             $(CRYPTO)/mp64_sha2_isa.v \
             $(CORE)/mp64_icache.v \
             $(PRIM)/mp64_sram_sp.v $(PRIM)/mp64_sram_dp.v \
             $(PRIM)/mp64_mul.v $(MEM)/mp64_memory.v $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# ==========================================================================
# Phase 4: Peripherals, Crypto & GPU
# ==========================================================================

phase4: peripherals rtc disk_controller disk_bus_dma byte_dma_arbiter \
        disk_units_dma crypto ntt kem nic mailbox chiplet_port \
        trng tile tacc tacc_vectors
	@echo ""
	@echo "--- Phase 4 complete ---"

# --- Peripherals (timer, UART, disk) ---
peripherals: tb_peripherals.vvp
	$(VVP) $<

tb_peripherals.vvp: tb_peripherals.v $(PERIPH)/mp64_timer.v \
                    $(PERIPH)/mp64_uart.v $(PERIPH)/mp64_disk.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- RTC: wall-clock set, validity, and one effect per bus access ---
rtc: tb_rtc.vvp
	$(VVP) $<

tb_rtc.vvp: tb_rtc.v $(PERIPH)/mp64_rtc.v ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $(filter %.v,$^)

# --- Checked storage controller with behavioral SDHC and byte DMA ---
disk_controller: tb_disk_controller.vvp
	$(VVP) $<

disk_lint:
	$(VERILATOR) --lint-only --Wall -Wno-fatal -Wno-UNUSEDPARAM \
		-I../pkg $(PERIPH)/mp64_disk.v

tb_disk_controller.vvp: tb_disk_controller.v sd_spi_model.v \
                        $(PERIPH)/mp64_disk.v ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

disk_bus_dma: tb_disk_bus_dma.vvp
	$(VVP) $<

tb_disk_bus_dma.vvp: tb_disk_bus_dma.v sd_spi_model.v \
                     $(PERIPH)/mp64_disk.v $(BUS)/mp64_bus.v \
                     $(MEM)/mp64_memory.v $(MEM)/mp64_extmem.v \
                     $(PRIM)/mp64_sram_dp.v \
                     ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Byte-DMA masters on one bus master port ---
# The bench runs at each of these master counts: two, a count that is not a
# power of two, and the machine's four storage units.
BYTE_DMA_MASTER_COUNTS := 2 3 4

byte_dma_arbiter: $(foreach n,$(BYTE_DMA_MASTER_COUNTS),tb_byte_dma_arbiter_$(n).vvp)
	@set -e; for bench in $^; do $(VVP) $$bench; done

tb_byte_dma_arbiter_%.vvp: tb_byte_dma_arbiter.v $(BUS)/mp64_byte_dma_arbiter.v
	$(IVERILOG) $(IVFLAGS) $(INC) -P tb_byte_dma_arbiter.MASTERS=$* -o $@ $^

byte_dma_arbiter_lint:
	$(VERILATOR) --lint-only --Wall $(BUS)/mp64_byte_dma_arbiter.v

# --- Every storage unit's disk on the disk's one DMA port ---
disk_units_dma: tb_disk_units_dma.vvp
	$(VVP) $<

tb_disk_units_dma.vvp: tb_disk_units_dma.v sd_spi_model.v \
                       $(PERIPH)/mp64_disk.v $(BUS)/mp64_byte_dma_arbiter.v \
                       $(BUS)/mp64_bus.v $(MEM)/mp64_memory.v \
                       $(PRIM)/mp64_sram_dp.v ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $(filter %.v,$^)

# --- Crypto (authoritative SHA3/Keccak/WOTS contracts plus AES regression) ---
crypto: sha3_keccak wots aes

sha3_keccak: tb_sha3_keccak.vvp
	$(VVP) $<

tb_sha3_keccak.vvp: tb_sha3_keccak.v \
                      $(CRYPTO)/mp64_sha3.v \
                      $(CRYPTO)/mp64_keccak_core.v \
                      ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_sha3_keccak -o $@ \
		tb_sha3_keccak.v $(CRYPTO)/mp64_sha3.v \
		$(CRYPTO)/mp64_keccak_core.v

wots: tb_wots.vvp
	$(VVP) $<

tb_wots.vvp: tb_wots.v \
               $(CRYPTO)/mp64_wots.v \
               $(CRYPTO)/mp64_sha3.v \
               $(CRYPTO)/mp64_keccak_core.v \
               ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_wots -o $@ \
		tb_wots.v $(CRYPTO)/mp64_wots.v $(CRYPTO)/mp64_sha3.v \
		$(CRYPTO)/mp64_keccak_core.v

aes: tb_aes.vvp
	$(VVP) $<

tb_aes.vvp: tb_aes.v $(CRYPTO)/mp64_aes.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- NTT ---
ntt: tb_ntt.vvp
	$(VVP) $<

tb_ntt.vvp: tb_ntt.v $(CRYPTO)/mp64_ntt.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- KEM ---
kem: tb_kem.vvp
	$(VVP) $<

tb_kem.vvp: tb_kem.v $(CRYPTO)/mp64_kem.v \
            $(CRYPTO)/mp64_sha3.v $(CRYPTO)/mp64_keccak_core.v \
            $(CRYPTO)/mp64_ntt.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- NIC ---
nic: tb_nic.vvp
	$(VVP) $<

nic_lint:
	$(VERILATOR) --lint-only --Wall -Wno-fatal -Wno-UNUSEDPARAM \
		-I../pkg $(PERIPH)/mp64_nic.v

tb_nic.vvp: tb_nic.v $(PERIPH)/mp64_nic.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

nic_bus: tb_nic_bus_dma.vvp
	$(VVP) $<

tb_nic_bus_dma.vvp: tb_nic_bus_dma.v $(PERIPH)/mp64_nic.v \
                    $(BUS)/mp64_bus.v $(MEM)/mp64_memory.v \
                    $(PRIM)/mp64_sram_dp.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Mailbox ---
mailbox: tb_mailbox.vvp tb_mailbox_ports.vvp
	$(VVP) tb_mailbox.vvp
	$(VVP) tb_mailbox_ports.vvp

tb_mailbox.vvp: tb_mailbox.v $(PERIPH)/mp64_mailbox.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

tb_mailbox_ports.vvp: tb_mailbox_ports.v $(PERIPH)/mp64_mailbox.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Chiplet port bridge ---
chiplet_port: tb_chiplet_port.vvp
	$(VVP) $<

tb_chiplet_port.vvp: tb_chiplet_port.v $(SOC)/mp64_chiplet_port.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- TRNG: health test, latched failure, and faulted reads through the bus ---
trng: tb_trng.vvp
	$(VVP) $<

tb_trng.vvp: tb_trng.v $(PERIPH)/mp64_trng.v $(BUS)/mp64_bus.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- TACC lifecycle state ---
tacc: tb_tacc.vvp
	$(VVP) $<

tb_tacc.vvp: tb_tacc.v $(GPU)/mp64_tacc.v ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Exact mixed-precision FP product and feedback ---
fp_exact: fp_exact_vectors_check tb_fp_exact.vvp
	$(VVP) tb_fp_exact.vvp

fp_exact_vectors_check: gen_fp_exact_vectors.py fp_exact_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_fp_exact_vectors.py > "$$tmp" && \
	    cmp "$$tmp" fp_exact_vectors.vec

tb_fp_exact.vvp: tb_fp_exact.v $(CORE)/mp64_fp_exact.v fp_exact_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
	    tb_fp_exact.v $(CORE)/mp64_fp_exact.v

# --- Tile-engine TACC timing ---
tamac_integer_vectors_check: gen_tamac_integer_vectors.py \
                             tamac_integer_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_tamac_integer_vectors.py > "$$tmp" && \
	    cmp "$$tmp" tamac_integer_vectors.vec

tamac_fp_vectors_check: gen_tamac_fp_vectors.py tamac_fp_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_tamac_fp_vectors.py > "$$tmp" && \
	    cmp "$$tmp" tamac_fp_vectors.vec

tacc_cycles: tamac_integer_vectors_check tamac_fp_vectors_check \
             tb_tacc_cycles.vvp
	$(VVP) tb_tacc_cycles.vvp

# The exact-cycle bench executes every checked-in emulator-generated integer
# and floating TAMAC image.  Keep one authoritative consumer rather than a
# second vector-only bench that could drift from timing and fault coverage.
tacc_vectors: tacc_cycles

tb_tacc_cycles.vvp: tb_tacc_cycles.v $(GPU)/mp64_tacc.v \
                    $(GPU)/mp64_tile.v $(TILE_FP_SRC) \
                    ../pkg/mp64_pkg.vh tamac_integer_vectors.vec \
                    tamac_fp_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
	    tb_tacc_cycles.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
	    $(TILE_FP_SRC) \
	    ../pkg/mp64_pkg.vh

# --- Multi-format FMA unit (FP32/FP64 element-wise datapath) ---
fma_unit: fma_vectors_check tb_fma_unit.vvp
	$(VVP) tb_fma_unit.vvp

fma_vectors_check: gen_fma_vectors.py fma_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_fma_vectors.py > "$$tmp" && \
	    cmp "$$tmp" fma_vectors.vec

tb_fma_unit.vvp: tb_fma_unit.v $(CORE)/mp64_fma.v $(CORE)/mp64_fp_round.v fma_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ tb_fma_unit.v $(CORE)/mp64_fma.v $(CORE)/mp64_fp_round.v

# --- Scalar FPU (EXT.FP engine) against shared/scalar_fp.py ---
fpu: fpu_vectors_check tb_fpu.vvp
	$(VVP) tb_fpu.vvp

fpu_vectors_check: gen_fpu_vectors.py fpu_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_fpu_vectors.py > "$$tmp" && \
	    cmp "$$tmp" fpu_vectors.vec

tb_fpu.vvp: tb_fpu.v $(FPU_SRC) ../pkg/mp64_pkg.vh ../pkg/mp64_cpu_funcs.vh \
            fpu_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ tb_fpu.v $(FPU_SRC)

# EXT.8 VSEL, TCMP, and TCVT golden vectors from the Python emulator.
tile_ext: tile_ext_vectors_check tb_tile_ext.vvp
	$(VVP) tb_tile_ext.vvp

tile_ext_vectors_check: gen_tile_ext_vectors.py tile_ext_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_tile_ext_vectors.py > "$$tmp" && \
	    cmp "$$tmp" tile_ext_vectors.vec

tb_tile_ext.vvp: tb_tile_ext.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
                 $(TILE_FP_SRC) ../pkg/mp64_pkg.vh tile_ext_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
	    tb_tile_ext.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
	    $(TILE_FP_SRC)

# --- Tile engine ---
tile: fp_exact fma_unit tile_fp tile_ext tb_tile.vvp tb_tile_write_ack.vvp
	$(VVP) tb_tile.vvp
	$(VVP) tb_tile_write_ack.vvp

# FP16/BF16 golden vectors from the Python emulator and shared exact reference.
tile_fp: tile_fp_vectors_check tb_tile_fp.vvp
	$(VVP) tb_tile_fp.vvp

tile_fp_vectors_check: gen_tile_fp_vectors.py tile_fp_vectors.vec
	@tmp=$$(mktemp); trap 'rm -f "$$tmp"' EXIT; \
	    python3 gen_tile_fp_vectors.py > "$$tmp" && \
	    cmp "$$tmp" tile_fp_vectors.vec

tb_tile_fp.vvp: tb_tile_fp.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
                $(TILE_FP_SRC) \
                ../pkg/mp64_pkg.vh tile_fp_vectors.vec
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
	    tb_tile_fp.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
	    $(TILE_FP_SRC)

tb_tile.vvp: tb_tile.v $(GPU)/mp64_tacc.v $(GPU)/mp64_tile.v \
             $(TILE_FP_SRC) \
             ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

tb_tile_write_ack.vvp: tb_tile_write_ack.v $(GPU)/mp64_tacc.v \
                       $(GPU)/mp64_tile.v \
                       $(TILE_FP_SRC) ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# ==========================================================================
# Phase 5: Integration (QoS, multicore, SoC)
# ==========================================================================

phase5: qos multicore_smoke core_bus_mux tile_port_arbiter tacc_soc \
        tacc_transfer soc_smoke soc_wots soc_tile_icache soc_chiplet \
        soc_elaborate
	@echo ""
	@echo "--- Phase 5 complete ---"

# --- QoS ---
qos: tb_qos.vvp
	$(VVP) $<

tb_qos.vvp: tb_qos.v $(BUS)/mp64_bus.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Multicore smoke ---
multicore_smoke: tb_multicore_smoke.vvp
	$(VVP) $<

tb_multicore_smoke.vvp: tb_multicore_smoke.v $(CORE)/mp64_cpu.v $(FPU_SRC) \
                        $(CORE)/mp64_dict.v $(CORE)/mp64_string.v \
                        $(CORE)/mp64_alu.v $(CORE)/mp64_bitfield.v \
                        $(CRYPTO)/mp64_crc_isa.v \
                        $(CRYPTO)/mp64_sha2_isa.v \
                        $(CORE)/mp64_icache.v \
                        $(PRIM)/mp64_sram_sp.v $(PRIM)/mp64_sram_dp.v \
                        $(PRIM)/mp64_mul.v $(MEM)/mp64_memory.v \
                        $(BUS)/mp64_bus.v $(PERIPH)/mp64_mailbox.v \
                        $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ \
		$(filter-out $(CPU_FUNCS_DEP),$^)

# --- Shared full-core data/I-cache bus ownership ---
core_bus_mux: tb_core_bus_mux.vvp
	$(VVP) $<

tb_core_bus_mux.vvp: tb_core_bus_mux.v $(SOC)/mp64_core_bus_mux.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Buffered shared tile-memory ownership and equal round-robin ---
tile_port_arbiter: tb_tile_port_arbiter.vvp
	$(VVP) $<

tb_tile_port_arbiter.vvp: tb_tile_port_arbiter.v \
                          $(SOC)/mp64_tile_port_arbiter.v
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- One chip-wide canonical TACC image stage ---
tacc_transfer: tb_tacc_transfer.vvp
	$(VVP) $<

tb_tacc_transfer.vvp: tb_tacc_transfer.v $(SOC)/mp64_tacc_transfer.v \
                      ../pkg/mp64_pkg.vh
	$(IVERILOG) $(IVFLAGS) $(INC) -o $@ $^

# --- Seven private/shared TACC domains on the production SoC topology ---
tacc_soc: tb_tacc_soc.vvp
	$(VVP) $<

tb_tacc_soc.vvp: tb_tacc_soc.v $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh \
                 $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_tacc_soc -o $@ \
		tb_tacc_soc.v $(SOC_ELAB_SRC)

# --- Standalone full-SoC elaboration (catches integration/port drift) ---
soc_smoke: tb_soc_smoke.vvp
	$(VVP) $<

tb_soc_smoke.vvp: tb_soc_smoke.v $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh \
                  $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_soc_smoke -o $@ \
		tb_soc_smoke.v $(SOC_ELAB_SRC)

# --- A chiplet port inside the SoC: lent memory, doorbells, sideband ---
soc_chiplet: tb_soc_chiplet.vvp
	$(VVP) $<

tb_soc_chiplet.vvp: tb_soc_chiplet.v $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh \
                    $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_soc_chiplet -o $@ \
		tb_soc_chiplet.v $(SOC_ELAB_SRC)

# --- Integrated WOTS requester, Bank0, and shared Keccak transaction ---
soc_wots: tb_soc_wots.vvp
	$(VVP) $<

tb_soc_wots.vvp: tb_soc_wots.v $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh \
                 $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_soc_wots -o $@ \
		tb_soc_wots.v $(SOC_ELAB_SRC)

soc_tile_icache: tb_soc_tile_icache.vvp
	$(VVP) $<

tb_soc_tile_icache.vvp: tb_soc_tile_icache.v $(SOC_ELAB_SRC) \
                        ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_soc_tile_icache -o $@ \
		tb_soc_tile_icache.v $(SOC_ELAB_SRC)

# --- 64-bit native & 8-bit EXT.IO8 single-arbitration bus-snooped Port I/O ---
port_io64: tb_port_io64.vvp
	$(VVP) $<

tb_port_io64.vvp: tb_port_io64.v $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh \
                  $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s tb_port_io64 -o $@ \
		tb_port_io64.v $(SOC_ELAB_SRC)

soc_elaborate: mp64_soc.vvp

mp64_soc.vvp: $(SOC_ELAB_SRC) ../pkg/mp64_pkg.vh $(CPU_FUNCS_DEP)
	$(IVERILOG) $(IVFLAGS) $(INC) -s mp64_soc -o $@ $(SOC_ELAB_SRC)
