# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Temporary import alias for the MegaPad-specific terminal attachment."""

from importlib import import_module as _import_module
import sys as _sys


_sys.modules[__name__] = _import_module("emulator.rich_terminal_host")
