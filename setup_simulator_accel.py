# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Build the independent native MegaForth semantic executor, and the
machine's user-mode network beside it.

    python setup_simulator_accel.py build_ext --inplace

The network, _mp64_slirp, links libslirp and GLib, which pkg-config finds.
It is a module of its own, so only a machine with a network loads them.

Both are compiled for the compiler's default target unless MP64_MARCH names
one, as MP64_MARCH=x86-64-v2 does for the release's baseline.
"""
import os
import shlex
import subprocess

import pybind11
from setuptools import Extension, setup
from setuptools.command.build_ext import build_ext

sanitizer = os.environ.get("MEGAFORTH_NATIVE_SANITIZER", "none")
if sanitizer not in ("none", "address-undefined"):
    raise SystemExit("MEGAFORTH_NATIVE_SANITIZER must be none or address-undefined")
target = [f"-march={os.environ['MP64_MARCH']}"] if os.environ.get("MP64_MARCH") else []
flags = ["-std=c++17", *target, "-ffp-contract=off", "-frounding-math", "-Wall", "-Wextra",
         "-fvisibility=hidden"]
links = []
if sanitizer == "none":
    flags += ["-O3"]
else:
    instrumentation = ["-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
    flags += ["-O1", "-g", "-fno-omit-frame-pointer", *instrumentation]
    links += instrumentation


def _pkg_config(*arguments: str) -> list[str]:
    try:
        result = subprocess.run(["pkg-config", *arguments, "slirp"],
                                capture_output=True, text=True, check=True)
    except (OSError, subprocess.CalledProcessError):
        raise SystemExit(
            "MegaPad's network module builds against libslirp, whose development "
            "files pkg-config cannot find (on Ubuntu: apt install libslirp-dev)")
    return shlex.split(result.stdout)


slirp_cflags = _pkg_config("--cflags")
slirp_libs = _pkg_config("--libs")
network_flags = ["-std=c++17", *target, "-Wall", "-Wextra", "-fvisibility=hidden",
                 "-O2" if sanitizer == "none" else "-O1"]
if sanitizer != "none":
    network_flags += ["-g", "-fno-omit-frame-pointer", *instrumentation]


class IsolatedBuildExt(build_ext):
    """Keep shared source objects specific to this extension's compile flags."""

    def finalize_options(self):
        super().finalize_options()
        self.build_temp = os.path.join(self.build_temp, "megaforth")

setup(
    cmdclass={"build_ext": IsolatedBuildExt},
    name="megaforth_native",
    version="0.1.0",
    ext_modules=[Extension(
        "_megaforth_native", [
            "simulator/accel/semantic_executor.cpp", "simulator/accel/dictionary.cpp",
            "simulator/accel/line_walker.cpp",
            "shared/accel/scalar_fp.cpp", "shared/accel/keccak.cpp",
            "shared/accel/tile_values.cpp",
            "shared/accel/chiplet_port.cpp", "shared/accel/chiplet_test_module.cpp",
            "shared/accel/storage_faults.cpp",
        ],
        depends=["simulator/accel/collected.h", "simulator/accel/guest_memory.h",
                 "simulator/accel/dictionary.h", "simulator/accel/crc_service.h",
                 "simulator/accel/crc_service_bindings.h",
                 "simulator/accel/storage_service.h",
                 "simulator/accel/storage_service_bindings.h",
                 "simulator/accel/tacc_service.h",
                 "simulator/accel/tacc_service_bindings.h",
                 "simulator/accel/platform_bindings.h",
                 "simulator/accel/core_scheduler.h",
                 "simulator/accel/parallel_rounds.h",
                 "shared/accel/mmio_device.h", "shared/accel/mailbox.h",
                 "shared/accel/audio_input.h", "shared/accel/audio_input_bindings.h",
                 "shared/accel/spinlock_bank.h",
                 "shared/accel/scalar_fp.h", "shared/accel/scalar_fp_bindings.h",
                 "shared/accel/keccak.h", "shared/accel/keccak_bindings.h",
                 "shared/accel/tile_values.h", "shared/accel/tile_values_bindings.h",
                 "shared/accel/tile_guard_bindings.h", "shared/accel/routine_call.h",
                 "shared/accel/mailbox_pending.h", "shared/accel/chiplet_bindings.h",
                 "shared/accel/chiplet_module.h", "shared/accel/chiplet_port.h",
                 "shared/accel/storage_faults.h", "shared/accel/storage_faults_bindings.h",
                 "shared/accel/crc.h"],
        define_macros=[("MP64_TEST_CHIPLET_BUILTIN", "1")],
        include_dirs=[pybind11.get_include()], language="c++",
        extra_compile_args=flags, extra_link_args=links,
    ), Extension(
        "_mp64_slirp", ["shared/accel/slirp_network.cpp"],
        include_dirs=[pybind11.get_include()], language="c++",
        extra_compile_args=network_flags + slirp_cflags,
        extra_link_args=links + slirp_libs,
    )],
)
