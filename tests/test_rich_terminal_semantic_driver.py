# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused core/driver tests for revision-bound semantic control events."""

from __future__ import annotations

from types import MappingProxyType, SimpleNamespace

import pytest

from rich_terminal.apt1 import (
    FrameEncoder,
    IncrementalFrameDecoder,
    MessageType,
)
from rich_terminal.driver import (
    DriverLimits,
    DriverStatus,
    RichTerminalDriver,
)
from rich_terminal.retained_model import (
    OwnerIdentity,
    OwnerLedger,
    OwnerQuotas,
    RetainedFeature,
    RetainedPolicy,
)
from rich_terminal.retained_scene import (
    ControlDefinition,
    ControlKind,
    ControlState,
    ObjectBounds,
    OwnerScene,
    RegionDefinition,
    RetainedScene,
    RetainedSceneModel,
    SceneModelState,
    SceneUsage,
)
from rich_terminal.retained_resources import RetainedResourceStore
from rich_terminal.semantic_content import (
    SemanticContentFlag,
    SemanticTextContent,
    SemanticTextItem,
    SemanticTextRole,
    SemanticTextState,
    StyleRun,
    TextStyle,
)
from rich_terminal.semantic_items import (
    ItemColumn,
    ItemColumnKind,
    ItemField,
    ItemRole,
    ItemState,
    ItemViewContent,
    ItemViewRole,
    ViewItem,
)
from rich_terminal.semantic_documents import (
    BlockKind,
    DocumentBlock,
    DocumentContent,
    DocumentFlag,
)
from rich_terminal.retained_wire import (
    ControlEvent,
    ControlEventKind,
    decode_control_event,
)
from rich_terminal.server import (
    RichTerminalCore,
    TerminalConfig,
    TerminalSessionError,
    TerminalState,
)
from rich_terminal.testing import FakeTerminalHost
from rich_terminal.transport import EgressWatermarks, HostPortLimits
from rich_terminal.update_authority import TerminalGeometry, TerminalUpdateAuthority


SESSION_ID = 0x0123456789ABCDEF
OWNER_ID = 7
OWNER_GENERATION = 3
MODEL_REVISION = 11
CONTROL_FRAME_BYTES = 80
BASE_FIXED_INPUT_FRAME_BYTES = 68


def _config() -> TerminalConfig:
    return TerminalConfig(
        max_payload=512,
        max_transaction_bytes=4_096,
        terminal_receive_credit=8_192,
        max_cells=4,
        max_feed_bytes=8_192,
        max_cols=2,
        max_rows=2,
        cols=2,
        rows=2,
    )


def _policy(
    *, controls: bool, collections: bool = False, items: bool = False,
    documents: bool = False,
) -> RetainedPolicy:
    features = RetainedFeature.CORE
    if controls:
        features |= RetainedFeature.CONTROLS
    if collections:
        features |= RetainedFeature.CONTROL_COLLECTIONS
    if items:
        features |= RetainedFeature.CONTROL_ITEMS
    if documents:
        features |= RetainedFeature.CONTROL_DOCUMENTS
    return RetainedPolicy(
        features=features,
        max_owner_records=2,
        max_live_owners=1,
        max_regions=2,
        max_resources=0,
        max_objects=4 if controls else 0,
        max_series=0,
        max_operations_per_transaction=8,
        max_resource_chunk_bytes=0,
        max_retained_transaction_bytes=4_096,
        total_resource_bytes=0,
        image_formats=0,
        max_image_width=0,
        max_image_height=0,
        max_path_points=0,
        max_glyph_run_bytes=0,
        max_samples_per_append=0,
        max_history_per_series=0,
        minimum_presentation_interval_us=0,
        total_sample_slots=0,
        total_utf8_bytes=128 if controls else 0,
        client_to_terminal_max_payload=512,
        terminal_to_client_max_payload=512,
        base_max_transaction_bytes=4_096,
    )


def _host_limits(ordinary_ingress_bytes: int) -> HostPortLimits:
    return HostPortLimits(
        egress=EgressWatermarks(8_192, 1_024, 8, 1),
        retained_publication_bytes=8_192,
        ingress_bytes=4_096 + ordinary_ingress_bytes,
        ingress_events=9,
        ingress_control_bytes=4_096,
        ingress_control_events=8,
        geometry_events=1,
    )


def _control_scene(
    clock: TerminalUpdateAuthority,
    policy: RetainedPolicy,
    *,
    menu_open: bool,
) -> tuple[OwnerLedger, RetainedSceneModel]:
    geometry = TerminalGeometry(2, 2, 0)
    owner = OwnerIdentity(SESSION_ID, 0, OWNER_ID, OWNER_GENERATION)
    owners = OwnerLedger(
        session_id=SESSION_ID,
        presentation_epoch=0,
        policy=policy,
    )
    controls_enabled = bool(policy.features & RetainedFeature.CONTROLS)
    owners.open(
        owner,
        OwnerQuotas(
            regions=1,
            resources=0,
            objects=4 if controls_enabled else 0,
            series=0,
            resource_bytes=0,
            utf8_bytes=64 if controls_enabled else 0,
            sample_slots=0,
        ),
    )
    model = RetainedSceneModel(
        clock=clock,
        owners=owners,
        resources=RetainedResourceStore(owners),
        geometry=geometry,
    )
    controls: dict[int, ControlDefinition] = {}
    if controls_enabled:
        visible_enabled = ControlState.VISIBLE | ControlState.ENABLED
        controls = {
            1: ControlDefinition(
                owner,
                1,
                ControlKind.MENU_BAR,
                visible_enabled,
                20,
                1,
                0,
                0,
                ObjectBounds(0, 0, 2, 1),
                "",
                "",
            ),
            2: ControlDefinition(
                owner,
                2,
                ControlKind.MENU,
                visible_enabled
                | (ControlState.OPEN if menu_open else ControlState(0)),
                0,
                1,
                1,
                0,
                None,
                "File",
                "",
            ),
            3: ControlDefinition(
                owner,
                3,
                ControlKind.MENU_ITEM,
                visible_enabled,
                0,
                1,
                2,
                0,
                None,
                "Open",
                "Ctrl+O",
            ),
        }
    region = RegionDefinition(
        owner, 1, 0, 0, 2, 2, 0, 0, 2, 2, 0, True, True, 0
    )
    owner_scene = OwnerScene(
        owner=owner,
        regions=MappingProxyType({1: region}),
        objects=MappingProxyType({}),
        series=MappingProxyType({}),
        usage=SceneUsage(
            regions=1,
            objects=len(controls),
            utf8_bytes=sum(
                len(control.label.encode("utf-8"))
                + len(control.shortcut.encode("utf-8"))
                for control in controls.values()
            ),
        ),
        controls=MappingProxyType(controls),
    )
    model._state = SceneModelState(
        revision=clock.revision,
        geometry=geometry,
        active=RetainedScene(MappingProxyType({OWNER_ID: owner_scene})),
        hidden=None,
        hidden_kind=None,
        requirement=None,
        retained_visible=True,
        retained_initialized=True,
    )
    return owners, model


def _active_core(
    *,
    controls: bool = True,
    menu_open: bool = True,
) -> RichTerminalCore:
    policy = _policy(controls=controls)
    clock = TerminalUpdateAuthority(
        presentation_epoch=0,
        revision=MODEL_REVISION,
        transaction_high_water=MODEL_REVISION,
    )
    owners, retained = _control_scene(clock, policy, menu_open=menu_open)
    core = RichTerminalCore(
        _config(),
        attachment_epoch=1,
        retained_policy=policy,
        session_id_factory=lambda: SESSION_ID,
    )

    # Establish the exact settled ACTIVE boundary under test without replaying
    # negotiation/PRESENT ingress, which has separate byte-oracle coverage.
    core._state = TerminalState.ACTIVE
    core._session_id = SESSION_ID
    core._encoder = FrameEncoder(SESSION_ID, max_payload=512)
    core._model = SimpleNamespace(awaiting_snapshot=False, transaction_open=False)
    core._clock = clock
    core._session_retained_policy = policy
    core._owner_ledger = owners
    core._retained_model = retained
    core._retained_enabled = True
    core._server_data_grant = 8_192
    return core


def _driver(core: RichTerminalCore) -> RichTerminalDriver:
    host = FakeTerminalHost()
    limits = _host_limits(104)
    lease = host.attach(limits)
    return RichTerminalDriver(
        lease,
        core,
        limits,
        DriverLimits(4_096, 3),
    )


def test_driver_retains_one_exact_control_event_without_mutating_scene() -> None:
    core = _active_core()
    driver = _driver(core)
    before = core.retained_state

    assert (
        driver.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
            modifiers=0x07,
        )
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_events == 1
    assert driver.pending_outbound_bytes == CONTROL_FRAME_BYTES
    record = driver._pending[0].record
    assert len(record.payload) == CONTROL_FRAME_BYTES
    assert not record.control
    frames = IncrementalFrameDecoder(SESSION_ID, max_payload=512).feed(record.payload)
    assert len(frames) == 1
    assert frames[0].message_type == MessageType.CONTROL_EVENT
    assert decode_control_event(frames[0].payload) == ControlEvent(
        OWNER_ID,
        OWNER_GENERATION,
        3,
        ControlEventKind.ACTIVATE,
        0x07,
        MODEL_REVISION,
    )
    assert core.retained_state is before


TEXT_AREA_ID = 4
TEXT_GRID_ID = 5
TEXT_REVISION = 5


def _text_item(key, row, column, span, role, text, runs=()):
    return SemanticTextItem(
        key, row, column, 1, span, role, SemanticTextState(0), text, runs
    )


def _text_controls(owner) -> dict[int, ControlDefinition]:
    content = SemanticTextRole.CONTENT
    area = SemanticTextContent(
        TEXT_REVISION, 2, 8, 0, 0, 2, 8, SemanticContentFlag(0), 2, 1, 0, 0,
        (
            _text_item(1, 0, 0, 8, content, "ab"),
            # "de" is a link.
            _text_item(
                2, 1, 0, 8, content, "cdef", (StyleRun(1, 2, TextStyle.LINK),)
            ),
        ),
    )
    grid = SemanticTextContent(
        TEXT_REVISION, 1, 2, 0, 0, 1, 2, SemanticContentFlag.READ_ONLY, 7, 0, 0, 0,
        (
            _text_item(7, 0, 0, 1, content, "x"),
            _text_item(8, 0, 1, 1, SemanticTextRole.ROW_HEADER, "h"),
        ),
    )
    visible_enabled = ControlState.VISIBLE | ControlState.ENABLED
    return {
        TEXT_AREA_ID: ControlDefinition(
            owner, TEXT_AREA_ID, ControlKind.TEXT_AREA, visible_enabled, 0, 1, 0,
            0, ObjectBounds(0, 0, 2, 1), "", "", area,
        ),
        TEXT_GRID_ID: ControlDefinition(
            owner, TEXT_GRID_ID, ControlKind.TEXT_GRID, visible_enabled, 0, 1, 0,
            0, ObjectBounds(0, 1, 2, 1), "", "", grid,
        ),
    }


def _text_core(*, collections: bool = True) -> RichTerminalCore:
    core = _active_core()
    policy = _policy(controls=True, collections=collections)
    owner = OwnerIdentity(SESSION_ID, 0, OWNER_ID, OWNER_GENERATION)
    state = core._retained_model._state
    owner_scene = state.active.owners[OWNER_ID]
    controls = dict(owner_scene.controls)
    controls.update(_text_controls(owner))
    patched = OwnerScene(
        owner=owner_scene.owner,
        regions=owner_scene.regions,
        objects=owner_scene.objects,
        series=owner_scene.series,
        usage=owner_scene.usage,
        controls=MappingProxyType(controls),
    )
    core._retained_model._state = SceneModelState(
        revision=state.revision,
        geometry=state.geometry,
        active=RetainedScene(MappingProxyType({OWNER_ID: patched})),
        hidden=None,
        hidden_kind=None,
        requirement=None,
        retained_visible=True,
        retained_initialized=True,
    )
    core._session_retained_policy = policy
    return core


def _send_text(driver, control_id, kind, **fields):
    return driver.send_control_event(
        OWNER_ID,
        OWNER_GENERATION,
        control_id,
        model_revision=MODEL_REVISION,
        event_kind=kind,
        **fields,
    )


def _sent_events(driver) -> list[ControlEvent]:
    """Decode every retained frame in order with one sequence-checking decoder."""

    decoder = IncrementalFrameDecoder(SESSION_ID, max_payload=512)
    events = []
    for pending in driver._pending:
        frames = decoder.feed(pending.record.payload)
        assert len(frames) == 1
        assert frames[0].message_type == MessageType.CONTROL_EVENT
        events.append(decode_control_event(frames[0].payload))
    return events


def test_driver_emits_positioned_events_only_for_carried_positions() -> None:
    core = _text_core()
    driver = _driver(core)
    before = core.retained_state
    position = {"content_revision": TEXT_REVISION, "item_key": 2, "scalar_offset": 4}

    assert (
        _send_text(driver, TEXT_AREA_ID, ControlEventKind.PLACE, modifiers=1, **position)
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_bytes == 40 + 64
    assert (
        _send_text(driver, TEXT_GRID_ID, ControlEventKind.SCROLL, wheel_y=2)
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_bytes == 40 + 64 + 40 + 48
    place, scroll = _sent_events(driver)
    assert place == ControlEvent(
        OWNER_ID,
        OWNER_GENERATION,
        TEXT_AREA_ID,
        ControlEventKind.PLACE,
        1,
        MODEL_REVISION,
        **position,
    )
    assert (scroll.control_id, scroll.event_kind, scroll.wheel_y) == (
        TEXT_GRID_ID,
        ControlEventKind.SCROLL,
        2,
    )
    assert core.retained_state is before


@pytest.mark.parametrize(
    ("control_id", "kind", "fields"),
    (
        # The offset must lie within the named row.
        (TEXT_AREA_ID, ControlEventKind.PLACE,
         {"content_revision": TEXT_REVISION, "item_key": 2, "scalar_offset": 5}),
        # A superseded content revision names nothing current.
        (TEXT_AREA_ID, ControlEventKind.EXTEND,
         {"content_revision": TEXT_REVISION - 1, "item_key": 2, "scalar_offset": 0}),
        # Grids select whole CONTENT items and never extend.
        (TEXT_GRID_ID, ControlEventKind.PLACE,
         {"content_revision": TEXT_REVISION, "item_key": 8, "scalar_offset": 0}),
        (TEXT_GRID_ID, ControlEventKind.EXTEND,
         {"content_revision": TEXT_REVISION, "item_key": 7, "scalar_offset": 0}),
        # Text roots are not activatable and menus take no positions.
        (TEXT_AREA_ID, ControlEventKind.ACTIVATE, {}),
        (3, ControlEventKind.PLACE,
         {"content_revision": TEXT_REVISION, "item_key": 1, "scalar_offset": 0}),
        (2, ControlEventKind.SCROLL, {"wheel_y": 1}),
        # FOLLOW names a character a link covers, and only in a text area.
        (TEXT_AREA_ID, ControlEventKind.FOLLOW,
         {"content_revision": TEXT_REVISION, "item_key": 2, "scalar_offset": 0}),
        (TEXT_AREA_ID, ControlEventKind.FOLLOW,
         {"content_revision": TEXT_REVISION, "item_key": 2, "scalar_offset": 3}),
        (TEXT_AREA_ID, ControlEventKind.FOLLOW,
         {"content_revision": TEXT_REVISION, "item_key": 1, "scalar_offset": 1}),
        (TEXT_GRID_ID, ControlEventKind.FOLLOW,
         {"content_revision": TEXT_REVISION, "item_key": 7, "scalar_offset": 0}),
    ),
)
def test_driver_refuses_positions_the_scene_does_not_carry(control_id, kind, fields):
    core = _text_core()
    driver = _driver(core)

    assert _send_text(driver, control_id, kind, **fields) is DriverStatus.INVALID
    assert driver.pending_outbound_events == 0


def test_driver_follows_a_link_the_scene_carries() -> None:
    core = _text_core()
    driver = _driver(core)
    position = {"content_revision": TEXT_REVISION, "item_key": 2, "scalar_offset": 2}

    assert (
        _send_text(driver, TEXT_AREA_ID, ControlEventKind.FOLLOW, modifiers=2, **position)
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_bytes == 40 + 64
    (follow,) = _sent_events(driver)
    assert follow == ControlEvent(
        OWNER_ID,
        OWNER_GENERATION,
        TEXT_AREA_ID,
        ControlEventKind.FOLLOW,
        2,
        MODEL_REVISION,
        **position,
    )


def test_positioned_events_require_the_collections_feature() -> None:
    core = _text_core(collections=False)
    driver = _driver(core)
    with pytest.raises(TerminalSessionError, match="RET_CONTROL_COLLECTIONS"):
        core.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            TEXT_GRID_ID,
            model_revision=MODEL_REVISION,
            event_kind=ControlEventKind.SCROLL,
            wheel_y=1,
        )
    assert (
        _send_text(driver, TEXT_GRID_ID, ControlEventKind.SCROLL, wheel_y=1)
        is DriverStatus.INVALID
    )


def test_driver_preflights_the_full_control_event_before_encoding(monkeypatch) -> None:
    core = _active_core()
    driver = _driver(core)
    checked = []
    before_sent = core._server_data_sent
    before = core.retained_state

    def reject_retention(additional_bytes: int, additional_events: int) -> bool:
        checked.append((additional_bytes, additional_events))
        return False

    monkeypatch.setattr(driver, "_can_retain", reject_retention)
    assert (
        driver.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
        )
        is DriverStatus.BACKPRESSURED
    )
    assert checked == [(CONTROL_FRAME_BYTES, 1)]
    assert core._server_data_sent == before_sent
    assert core.retained_state is before


def test_attach_preserves_cell_only_floor_and_admits_control_configuration() -> None:
    class AttachSpy:
        called = False

        def attach_rich_terminal(self, limits):
            self.called = True
            raise AssertionError("capacity validation reached attachment")

    system = AttachSpy()
    with pytest.raises(ValueError, match="fixed-size input frame"):
        RichTerminalDriver.attach(
            system,
            _host_limits(BASE_FIXED_INPUT_FRAME_BYTES - 1),
            _config(),
            DriverLimits(4_096, 3),
        )
    assert not system.called

    with pytest.raises(AssertionError, match="reached attachment"):
        RichTerminalDriver.attach(
            system,
            _host_limits(BASE_FIXED_INPUT_FRAME_BYTES),
            _config(),
            DriverLimits(4_096, 3),
        )
    assert system.called

    system.called = False
    with pytest.raises(AssertionError, match="reached attachment"):
        RichTerminalDriver.attach(
            system,
            _host_limits(104),
            _config(),
            DriverLimits(4_096, 3),
            retained_policy=_policy(controls=True),
        )
    assert system.called


def test_driver_preserves_state_when_core_credit_backpressures_event() -> None:
    core = _active_core()
    core._server_data_grant = CONTROL_FRAME_BYTES - 1
    core._server_data_sent = 0
    driver = _driver(core)
    before = core.retained_state

    assert (
        driver.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
        )
        is DriverStatus.BACKPRESSURED
    )
    assert core._server_data_sent == 0
    assert driver.pending_outbound_events == 0
    assert driver.pending_outbound_bytes == 0
    assert core.retained_state is before


def test_core_rejects_feature_revision_owner_and_closed_ancestry() -> None:
    no_controls = _active_core(controls=False)
    with pytest.raises(TerminalSessionError, match="RET_CONTROLS"):
        no_controls.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
        )

    core = _active_core()
    before = core.retained_state
    with pytest.raises(TypeError, match="model_revision"):
        core.send_control_event(OWNER_ID, OWNER_GENERATION, 3)
    with pytest.raises(TerminalSessionError, match="current model revision"):
        core.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION - 1,
        )
    with pytest.raises(TerminalSessionError, match="not interactable"):
        core.send_control_event(
            OWNER_ID,
            OWNER_GENERATION + 1,
            3,
            model_revision=MODEL_REVISION,
        )

    closed = _active_core(menu_open=False)
    closed_before = closed.retained_state
    with pytest.raises(TerminalSessionError, match="not interactable"):
        closed.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
        )
    assert core.retained_state is before
    assert closed.retained_state is closed_before


def test_driver_maps_malformed_and_ineligible_controls_to_invalid() -> None:
    driver = _driver(_active_core(menu_open=False))
    assert (
        driver.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
        )
        is DriverStatus.INVALID
    )
    assert (
        driver.send_control_event(
            OWNER_ID,
            OWNER_GENERATION,
            3,
            model_revision=MODEL_REVISION,
            modifiers=0x40,
        )
        is DriverStatus.INVALID
    )
    assert driver.pending_outbound_events == 0
    assert driver.pending_outbound_bytes == 0


def test_driver_maps_closed_and_failed_lifetimes_before_control_validation() -> None:
    stale = _driver(_active_core())
    stale._closed = True
    assert (
        stale.send_control_event(0, 0, 0, model_revision=MODEL_REVISION)
        is DriverStatus.STALE
    )

    failed = _driver(_active_core())
    failed._failure_reason = "latched"
    assert (
        failed.send_control_event(0, 0, 0, model_revision=MODEL_REVISION)
        is DriverStatus.FAILED
    )


# --- Item views --------------------------------------------------------------

ITEM_VIEW_ID = 60
ITEM_REVISION = 5


def _item_view_controls(owner) -> dict[int, ControlDefinition]:
    S = ItemState

    def item(key, ordinal, text, parent=0, depth=0, state=0):
        return ViewItem(key, parent, ordinal, depth, S(state), ItemRole.ITEM,
                        (ItemField(text),))

    tree = ItemViewContent(
        ITEM_REVISION, ItemViewRole.TREE, 0, (ItemColumn(ItemColumnKind.TEXT),),
        6, 0, 5,
        (
            item(1, 0, "/", state=S.EXPANDABLE | S.EXPANDED),
            item(2, 1, "docs", 1, 1, S.EXPANDABLE),
            item(3, 2, "notes.md", 1, 1, S.SELECTED),
            item(4, 3, "todo", 1, 1, S.CHECKABLE),
            item(5, 4, "locked", 1, 1, S.UNAVAILABLE),
            # Carried, but past the viewport.
            item(6, 5, "zeta", 1, 1),
        ),
    )
    return {
        ITEM_VIEW_ID: ControlDefinition(
            owner, ITEM_VIEW_ID, ControlKind.ITEM_VIEW,
            ControlState.VISIBLE | ControlState.ENABLED, 0, 1, 0, 0,
            ObjectBounds(0, 0, 2, 2), "", "", tree,
        ),
    }


def _item_core(*, items: bool = True) -> RichTerminalCore:
    core = _text_core()
    owner = OwnerIdentity(SESSION_ID, 0, OWNER_ID, OWNER_GENERATION)
    state = core._retained_model._state
    owner_scene = state.active.owners[OWNER_ID]
    controls = dict(owner_scene.controls)
    controls.update(_item_view_controls(owner))
    patched = OwnerScene(
        owner=owner_scene.owner,
        regions=owner_scene.regions,
        objects=owner_scene.objects,
        series=owner_scene.series,
        usage=owner_scene.usage,
        controls=MappingProxyType(controls),
    )
    core._retained_model._state = SceneModelState(
        revision=state.revision,
        geometry=state.geometry,
        active=RetainedScene(MappingProxyType({OWNER_ID: patched})),
        hidden=None,
        hidden_kind=None,
        requirement=None,
        retained_visible=True,
        retained_initialized=True,
    )
    core._session_retained_policy = _policy(controls=True, collections=True, items=items)
    return core


def test_driver_emits_item_events_for_shown_items() -> None:
    for kind, key in (
        (ControlEventKind.SELECT, 3),
        (ControlEventKind.OPEN, 3),
        (ControlEventKind.EXPAND, 2),
        (ControlEventKind.COLLAPSE, 1),
        (ControlEventKind.CHECK, 4),
    ):
        core = _item_core()
        before = core.retained_state
        driver = _driver(core)
        assert (
            _send_text(driver, ITEM_VIEW_ID, kind, modifiers=1,
                       content_revision=ITEM_REVISION, item_key=key)
            is DriverStatus.PROGRESS
        )
        assert driver.pending_outbound_bytes == 40 + 64
        (event,) = _sent_events(driver)
        assert event == ControlEvent(
            OWNER_ID, OWNER_GENERATION, ITEM_VIEW_ID, kind, 1, MODEL_REVISION,
            content_revision=ITEM_REVISION, item_key=key,
        )
        assert core.retained_state is before
    driver = _driver(_item_core())
    assert (
        _send_text(driver, ITEM_VIEW_ID, ControlEventKind.SCROLL, wheel_y=-1)
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_bytes == 40 + 48


@pytest.mark.parametrize(
    ("control_id", "kind", "key"),
    (
        (ITEM_VIEW_ID, ControlEventKind.EXPAND, 1),    # already expanded
        (ITEM_VIEW_ID, ControlEventKind.COLLAPSE, 2),  # not expanded
        (ITEM_VIEW_ID, ControlEventKind.EXPAND, 3),    # not expandable
        (ITEM_VIEW_ID, ControlEventKind.CHECK, 3),     # not checkable
        (ITEM_VIEW_ID, ControlEventKind.SELECT, 5),    # unavailable
        (ITEM_VIEW_ID, ControlEventKind.OPEN, 5),
        (ITEM_VIEW_ID, ControlEventKind.SELECT, 6),    # past the viewport
        (ITEM_VIEW_ID, ControlEventKind.SELECT, 99),   # not carried
        (TEXT_AREA_ID, ControlEventKind.SELECT, 1),    # not an item view
    ),
)
def test_driver_refuses_item_events_the_scene_does_not_allow(control_id, kind, key):
    driver = _driver(_item_core())
    assert (
        _send_text(driver, control_id, kind, content_revision=ITEM_REVISION, item_key=key)
        is DriverStatus.INVALID
    )
    stale = _send_text(driver, ITEM_VIEW_ID, ControlEventKind.SELECT,
                       content_revision=ITEM_REVISION - 1, item_key=3)
    assert stale is DriverStatus.INVALID
    assert driver.pending_outbound_events == 0


def test_item_events_require_the_items_feature() -> None:
    core = _item_core(items=False)
    with pytest.raises(TerminalSessionError, match="RET_CONTROL_ITEMS"):
        core.send_control_event(
            OWNER_ID, OWNER_GENERATION, ITEM_VIEW_ID,
            model_revision=MODEL_REVISION,
            event_kind=ControlEventKind.SELECT,
            content_revision=ITEM_REVISION, item_key=3,
        )
    # Without the feature an item view is no scroll target either.
    driver = _driver(core)
    assert (
        _send_text(driver, ITEM_VIEW_ID, ControlEventKind.SCROLL, wheel_y=1)
        is DriverStatus.INVALID
    )


# --- Documents ---------------------------------------------------------------

DOCUMENT_ID = 70
DOCUMENT_REVISION = 9


def _document_core(*, documents: bool = True) -> RichTerminalCore:
    """A two-row document: a link on its first row, and one on a row the
    root does not show."""

    core = _text_core()
    owner = OwnerIdentity(SESSION_ID, 0, OWNER_ID, OWNER_GENERATION)
    content = DocumentContent(
        DOCUMENT_REVISION,
        DocumentFlag(0),
        (
            DocumentBlock(1, BlockKind.PARAGRAPH, "See notes now.",
                          runs=(StyleRun(4, 5, TextStyle.LINK),)),
            DocumentBlock(2, BlockKind.PARAGRAPH, "Later link.", rows_before=1,
                          runs=(StyleRun(6, 4, TextStyle.LINK),)),
        ),
    )
    state = core._retained_model._state
    owner_scene = state.active.owners[OWNER_ID]
    controls = dict(owner_scene.controls)
    controls[DOCUMENT_ID] = ControlDefinition(
        owner, DOCUMENT_ID, ControlKind.DOCUMENT,
        ControlState.VISIBLE | ControlState.ENABLED, 0, 1, 0, 0,
        ObjectBounds(0, 0, 20, 2), "", "", content,
    )
    patched = OwnerScene(
        owner=owner_scene.owner,
        regions=owner_scene.regions,
        objects=owner_scene.objects,
        series=owner_scene.series,
        usage=owner_scene.usage,
        controls=MappingProxyType(controls),
    )
    core._retained_model._state = SceneModelState(
        revision=state.revision,
        geometry=state.geometry,
        active=RetainedScene(MappingProxyType({OWNER_ID: patched})),
        hidden=None,
        hidden_kind=None,
        requirement=None,
        retained_visible=True,
        retained_initialized=True,
    )
    core._session_retained_policy = _policy(
        controls=True, collections=True, documents=documents
    )
    return core


def test_driver_follows_a_link_the_document_shows() -> None:
    core = _document_core()
    before = core.retained_state
    driver = _driver(core)
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.FOLLOW,
                   content_revision=DOCUMENT_REVISION, item_key=1, scalar_offset=6)
        is DriverStatus.PROGRESS
    )
    (event,) = _sent_events(driver)
    assert event == ControlEvent(
        OWNER_ID, OWNER_GENERATION, DOCUMENT_ID, ControlEventKind.FOLLOW, 0,
        MODEL_REVISION, content_revision=DOCUMENT_REVISION, item_key=1, scalar_offset=6,
    )
    assert core.retained_state is before
    driver = _driver(_document_core())
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.SCROLL, wheel_y=3)
        is DriverStatus.PROGRESS
    )
    assert driver.pending_outbound_bytes == 40 + 48


@pytest.mark.parametrize(
    ("revision", "key", "offset"),
    (
        (DOCUMENT_REVISION, 1, 0),        # plain text
        (DOCUMENT_REVISION, 2, 6),        # a link on a row the root does not show
        (DOCUMENT_REVISION, 9, 0),        # not carried
        (DOCUMENT_REVISION - 1, 1, 6),    # a superseded revision
    ),
)
def test_driver_refuses_follows_the_document_does_not_show(revision, key, offset):
    driver = _driver(_document_core())
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.FOLLOW,
                   content_revision=revision, item_key=key, scalar_offset=offset)
        is DriverStatus.INVALID
    )
    # A document takes no PLACE.
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.PLACE,
                   content_revision=DOCUMENT_REVISION, item_key=1, scalar_offset=6)
        is DriverStatus.INVALID
    )
    assert driver.pending_outbound_events == 0


def test_document_events_require_the_documents_feature() -> None:
    driver = _driver(_document_core(documents=False))
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.FOLLOW,
                   content_revision=DOCUMENT_REVISION, item_key=1, scalar_offset=6)
        is DriverStatus.INVALID
    )
    assert (
        _send_text(driver, DOCUMENT_ID, ControlEventKind.SCROLL, wheel_y=1)
        is DriverStatus.INVALID
    )

