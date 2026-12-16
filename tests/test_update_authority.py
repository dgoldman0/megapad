# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused tests for the shared APT terminal update authority."""

from __future__ import annotations

import pytest

from rich_terminal.apt1 import UINT32_MAX, UINT64_MAX
from rich_terminal.update_authority import (
    TerminalUpdateAuthority,
    TerminalGeometry,
    TerminalUpdateError,
    TransactionFamily,
)


def test_cell_and_present_share_transaction_id_and_revision_domains():
    clock = TerminalUpdateAuthority(presentation_epoch=7)

    # SNAPSHOT is deliberately a mode of the CELL family.  Its first success
    # advances the same clock that subsequent retained transactions use.
    snapshot = clock.reserve(TransactionFamily.CELL, 1, 0)
    assert clock.next_revision(snapshot) == 1
    result = clock.complete_success(snapshot)
    assert (result.transaction_id, result.revision, result.succeeded) == (1, 1, True)
    assert clock.open_transaction is None

    with pytest.raises(TerminalUpdateError, match="result is outstanding"):
        clock.reserve(TransactionFamily.PRESENT, 2, 1)

    assert clock.settle_result(1) is result
    retained = clock.reserve(TransactionFamily.PRESENT, 2, 1)
    assert clock.complete_success(retained).revision == 2
    clock.settle_result(2)

    cell_delta = clock.reserve(TransactionFamily.CELL, 3, 2)
    assert clock.complete_success(cell_delta).revision == 3
    clock.settle_result(3)
    assert clock.transaction_high_water == 3


def test_rejected_begin_owns_stream_until_commit_then_holds_result_gate():
    clock = TerminalUpdateAuthority(presentation_epoch=0, revision=4)

    with pytest.raises(TerminalUpdateError, match="base revision"):
        clock.reserve(TransactionFamily.PRESENT, 9, 3)

    rejected = clock.open_transaction
    assert rejected is not None
    assert rejected.family is TransactionFamily.PRESENT
    assert (rejected.transaction_id, rejected.base_revision, rejected.admitted) == (
        9, 3, False
    )
    assert clock.transaction_high_water == 9
    assert clock.outstanding_result is None

    with pytest.raises(TerminalUpdateError, match="already open"):
        clock.reserve(TransactionFamily.CELL, 10, 4)
    with pytest.raises(TerminalUpdateError, match="cannot complete successfully"):
        clock.complete_success(rejected)

    rejected_result = clock.complete_rejected(rejected)
    assert (rejected_result.transaction_id, rejected_result.revision) == (9, 4)
    with pytest.raises(TerminalUpdateError, match="result is outstanding"):
        clock.reserve(TransactionFamily.CELL, 10, 4)
    clock.settle_result(9)
    lease = clock.reserve(TransactionFamily.CELL, 10, 4)
    rejected_commit = clock.complete_rejected(lease)
    assert rejected_commit.revision == 4
    clock.settle_result(10)

    # A stale ID is also an ordered semantic rejection.  It does not move the
    # high-water mark but it does occupy the transaction slot until COMMIT.
    with pytest.raises(TerminalUpdateError, match="monotonically"):
        clock.reserve(TransactionFamily.PRESENT, 9, 4)
    assert clock.transaction_high_water == 10
    assert clock.outstanding_result is None
    stale = clock.open_transaction
    assert stale is not None and stale.transaction_id == 9


def test_abort_of_rejected_begin_produces_no_result():
    clock = TerminalUpdateAuthority(presentation_epoch=2, revision=6)

    with pytest.raises(TerminalUpdateError, match="base revision"):
        clock.reserve(TransactionFamily.CELL, 4, 5)
    rejected = clock.open_transaction
    assert rejected is not None and not rejected.admitted

    clock.abort(rejected)

    assert clock.open_transaction is None
    assert clock.outstanding_result is None
    assert clock.revision == 6
    assert clock.transaction_high_water == 4
    followup = clock.reserve(TransactionFamily.PRESENT, 5, 6)
    assert followup.admitted


def test_abort_releases_transaction_without_revision_or_result():
    clock = TerminalUpdateAuthority(presentation_epoch=3, revision=8)
    lease = clock.reserve(TransactionFamily.PRESENT, 17, 8)

    clock.abort(lease)

    assert clock.revision == 8
    assert clock.transaction_high_water == 17
    assert clock.open_transaction is None
    assert clock.outstanding_result is None
    next_lease = clock.reserve(TransactionFamily.CELL, 18, 8)
    assert next_lease.presentation_epoch == 3


def test_soft_reset_requires_settlement_and_restarts_only_epoch_domains():
    clock = TerminalUpdateAuthority(
        presentation_epoch=4, revision=12, transaction_high_water=20
    )
    lease = clock.reserve(TransactionFamily.OWNER_DROP, 21, 12)
    clock.complete_success(lease)

    with pytest.raises(TerminalUpdateError, match="must settle"):
        clock.soft_reset(5)

    clock.settle_result(21)
    clock.soft_reset(5)
    assert clock.presentation_epoch == 5
    assert clock.revision == 0
    assert clock.transaction_high_water == 0

    with pytest.raises(TerminalUpdateError, match="plus one"):
        clock.soft_reset(7)


def test_geometry_has_unsigned_wire_bounds_without_policy_caps():
    geometry = TerminalGeometry(UINT32_MAX, UINT32_MAX, UINT64_MAX)
    assert geometry.cols == UINT32_MAX
    assert geometry.rows == UINT32_MAX
    assert geometry.generation == UINT64_MAX

    with pytest.raises(ValueError, match="between 1"):
        TerminalGeometry(0, 1)
    with pytest.raises(TypeError, match="not bool"):
        TerminalGeometry(True, 1)


def test_wrong_lease_cannot_mutate_the_open_authority():
    first = TerminalUpdateAuthority(presentation_epoch=0)
    second = TerminalUpdateAuthority(presentation_epoch=0)
    lease = first.reserve(TransactionFamily.CELL, 1, 0)
    foreign = second.reserve(TransactionFamily.CELL, 1, 0)

    with pytest.raises(TerminalUpdateError, match="not the open authority"):
        first.complete_success(foreign)

    assert first.open_transaction is lease
    assert first.revision == 0
