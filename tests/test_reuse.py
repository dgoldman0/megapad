# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Verify REUSE 3.3 licensing and copyright compliance for MegaPad."""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]


def test_reuse_lint() -> None:
    result = subprocess.run(
        [
            sys.executable,
            "-m",
            "reuse",
            "--no-multiprocessing",
            "--root",
            str(REPO_ROOT),
            "lint",
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, (
        f"reuse lint failed (exit {result.returncode}):\n"
        f"{result.stdout}\n{result.stderr}"
    )
