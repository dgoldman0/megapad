# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""R16-R31 on a microcore: the emulator's half of the RTL comparison.

``rtl/sim/gen_micro_rex_program.py`` assembles two programs that use
registers R16-R31 in every register field a microcore decodes, and writes
the expected machine state from the emulator's Python microcore beside the
RTL benches.  ``tb_cpu_micro.v`` and ``tb_cluster.v`` run the same bytes on
the RTL microcore and compare every register, FLAGS, PSEL, XSEL, SPSEL,
FPCSR and the 4 KiB memory image with that file.  These cases hold the
emulator to the same file: the checked-in programs and states must be what
the generator produces today, and the native microcore must reach the same
state as the Python oracle.
"""

from __future__ import annotations

import importlib.util
from pathlib import Path

from emulator.accel_wrapper import Megapad64Micro, TrapError
from asm import assemble
from emulator.system import MegapadSystem


REPO = Path(__file__).resolve().parents[1]
SIM = REPO / "rtl" / "sim"


def _generator():
    spec = importlib.util.spec_from_file_location(
        "gen_micro_rex_program", SIM / "gen_micro_rex_program.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


GEN = _generator()


def _expected(name: str) -> list[int]:
    lines = (SIM / f"{name}_expected.hex").read_text().splitlines()
    return [int(line, 16) for line in lines if not line.startswith("//")]


def _run_native(cpu, label: str) -> int:
    steps = 0
    while not cpu.halted:
        steps += 1
        assert steps <= GEN.STEP_LIMIT, f"{label} did not halt"
        try:
            cpu.step()
        except TrapError as trap:
            cpu._trap(trap.ivec_id)
    return steps


def test_checked_in_programs_and_states_match_the_generator():
    """The RTL benches read exactly what the emulator produces today."""
    for name, text in GEN.outputs().items():
        assert (SIM / name).read_text() == text, name


def test_rtl_reads_the_same_bytes_the_generator_assembles():
    for name, source in (("micro_rex", GEN.micro_source()),
                         ("cluster_rex", GEN.cluster_source())):
        lines = (SIM / f"{name}_program.hex").read_text().splitlines()
        code = bytes(int(line, 16) for line in lines
                     if not line.startswith("//"))
        assert code == assemble(source), name


def test_local_program_leaves_every_high_register_written():
    """micro_rex ends with a value of its own in each of R16-R31."""
    expected = _expected("micro_rex")
    assert [reg for reg in range(16, 32) if expected[reg] == 0] == []


def test_native_microcore_matches_the_python_oracle_on_the_local_program():
    code = assemble(GEN.micro_source())
    cpu = Megapad64Micro(mem_size=GEN.MEM_SIZE, core_id=4, num_cores=16)
    cpu.load_bytes(0, code)
    cpu.pc = 0
    _run_native(cpu, "micro_rex")
    state = GEN.final_state(cpu, bytes(cpu.mem[:GEN.MEM_SIZE]))
    assert state == _expected("micro_rex")


def test_native_cluster_matches_the_python_oracle_on_the_shared_units():
    system = MegapadSystem(
        ram_size=GEN.MEM_SIZE,
        num_cores=1,
        num_clusters=1,
        hbw_size=0,
        ext_mem_size=0,
        vram_size=0,
        worker_count=1,
    )
    cluster = system.clusters[0]
    cluster.set_enabled(True)
    code = assemble(GEN.cluster_source())
    system.load_binary(0, code)
    cpu = cluster.cores[0]
    cpu.pc = 0
    _run_native(cpu, "cluster_rex")
    state = GEN.final_state(cpu, bytes(cpu.mem[:GEN.MEM_SIZE]))
    assert state == _expected("cluster_rex")
