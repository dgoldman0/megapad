# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Stable public surface for MegaPad's additive rich-terminal port."""

from .cell_model import Cell, Cursor, TerminalView
from .driver import (
    DriverLimits,
    DriverServiceResult,
    DriverStatus,
    LinkPace,
    RichTerminalDriver,
)
from .server import TerminalConfig, TerminalSessionError, TerminalState
from .testing import FakeTerminalHost
from .transport import (
    AdmissionStatus,
    BoundedEgressQueue,
    EgressBatch,
    EgressDelivery,
    EgressPoll,
    EgressWatermarks,
    GeometryRecord,
    HostPortLimits,
    IngressRecord,
    ResizeRecord,
    ScheduledEventPoll,
    ScheduledHostEvent,
    TerminalHost,
    TerminalHostLease,
)


__all__ = [
    "AdmissionStatus",
    "BoundedEgressQueue",
    "Cell",
    "Cursor",
    "DriverLimits",
    "DriverServiceResult",
    "DriverStatus",
    "EgressBatch",
    "EgressDelivery",
    "EgressPoll",
    "EgressWatermarks",
    "FakeTerminalHost",
    "GeometryRecord",
    "HostPortLimits",
    "IngressRecord",
    "LinkPace",
    "RichTerminalDriver",
    "ResizeRecord",
    "ScheduledEventPoll",
    "ScheduledHostEvent",
    "TerminalHost",
    "TerminalHostLease",
    "TerminalConfig",
    "TerminalSessionError",
    "TerminalState",
    "TerminalView",
]
