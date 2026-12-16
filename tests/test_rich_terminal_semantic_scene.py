# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused immutable scene tests for the retained semantic-control family."""

from __future__ import annotations

from dataclasses import replace

import pytest

from rich_terminal.apt1 import UINT32_MAX
from rich_terminal.retained_model import (
    OwnerIdentity,
    OwnerLedger,
    OwnerQuotas,
    RetainedFeature,
    RetainedPolicy,
)
from rich_terminal.retained_scene import (
    CommitDisposition,
    ControlDefinition,
    ControlKind,
    ControlState,
    GlyphRunBody,
    ObjectBounds,
    ObjectDefinition,
    RGBA,
    RegionDefinition,
    RetainedMode,
    RetainedSceneModel,
    SceneErrorCode,
    SceneModelError,
)
from rich_terminal.retained_resources import RetainedResourceStore
from rich_terminal.semantic_content import (
    SemanticContentFlag,
    SemanticTextContent,
    SemanticTextItem,
    SemanticTextRole,
    SemanticTextState,
)
from rich_terminal.semantic_documents import (
    BlockKind,
    DocumentBlock,
    DocumentContent,
    DocumentFlag,
)
from rich_terminal.update_authority import (
    TerminalGeometry,
    TerminalUpdateAuthority,
    TransactionFamily,
)


SESSION_ID = 0x1020304050607080
EPOCH = 3
GEOMETRY = TerminalGeometry(24, 12, 0)
FULL_BOUNDS = ObjectBounds(0, 0, 24, 2)


def _policy(
    *,
    object_capacity: int = 16,
    control_collections: bool = False,
    documents: bool = False,
) -> RetainedPolicy:
    features = RetainedFeature.CORE | RetainedFeature.CONTROLS
    if control_collections:
        features |= RetainedFeature.CONTROL_COLLECTIONS
    if documents:
        features |= RetainedFeature.CONTROL_DOCUMENTS
    return RetainedPolicy(
        features=features,
        max_owner_records=2,
        max_live_owners=2,
        max_regions=4,
        max_resources=0,
        max_objects=object_capacity,
        max_series=0,
        max_operations_per_transaction=16,
        max_resource_chunk_bytes=0,
        max_retained_transaction_bytes=4096,
        total_resource_bytes=0,
        image_formats=0,
        max_image_width=0,
        max_image_height=0,
        max_path_points=0,
        max_glyph_run_bytes=32,
        max_samples_per_append=0,
        max_history_per_series=0,
        minimum_presentation_interval_us=0,
        total_sample_slots=0,
        total_utf8_bytes=256,
        client_to_terminal_max_payload=512,
        terminal_to_client_max_payload=128,
        base_max_transaction_bytes=8192,
    )


def _domain(
    *,
    object_quota: int = 12,
    object_capacity: int = 16,
    control_collections: bool = False,
    documents: bool = False,
):
    clock = TerminalUpdateAuthority(
        presentation_epoch=EPOCH,
        revision=1,
        transaction_high_water=1,
    )
    owner = OwnerIdentity(SESSION_ID, EPOCH, 7, 2)
    ledger = OwnerLedger(
        session_id=SESSION_ID,
        presentation_epoch=EPOCH,
        policy=_policy(
            object_capacity=object_capacity,
            control_collections=control_collections,
            documents=documents,
        ),
    )
    ledger.open(
        owner,
        OwnerQuotas(1, 0, object_quota, 0, 0, 192, 0),
    )
    scene = RetainedSceneModel(
        clock=clock,
        owners=ledger,
        resources=RetainedResourceStore(ledger),
        geometry=GEOMETRY,
    )
    return clock, ledger, owner, scene


def _begin(clock, scene, transaction_id: int, mode: RetainedMode):
    lease = clock.reserve(TransactionFamily.PRESENT, transaction_id, clock.revision)
    scene.begin(lease, mode, GEOMETRY)


def _install(clock, scene, disposition: CommitDisposition):
    prepared = scene.prepare_commit(disposition)
    result = scene.install_prepared(prepared)
    clock.settle_result(result.transaction_id)


def _region(owner):
    return RegionDefinition(
        owner, 1, 0, 0, 24, 12, 0, 0, 24, 12, 3, True, True, 0
    )


def _control(
    owner,
    control_id: int,
    kind: ControlKind,
    *,
    parent: int = 0,
    order: int = 0,
    state: ControlState = ControlState.VISIBLE | ControlState.ENABLED,
    label: str = "",
    shortcut: str = "",
):
    return ControlDefinition(
        owner=owner,
        control_id=control_id,
        kind=kind,
        state=state,
        z_order=20 if kind is ControlKind.MENU_BAR else 0,
        region_id=1,
        parent_control_id=parent,
        order=order,
        bounds=FULL_BOUNDS if kind is ControlKind.MENU_BAR else None,
        label=label,
        shortcut=shortcut,
    )


def _text_area_content(
    revision: int,
    texts: tuple[str, ...] = ("first", "second"),
) -> SemanticTextContent:
    return SemanticTextContent(
        revision,
        max(1, len(texts)),
        8,
        0,
        0,
        max(1, len(texts)),
        8,
        SemanticContentFlag(0),
        len(texts),
        0,
        0,
        0,
        tuple(
            SemanticTextItem(
                index + 1,
                index,
                0,
                1,
                8,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                text,
            )
            for index, text in enumerate(texts)
        ),
    )


def _text_area(owner, content: SemanticTextContent) -> ControlDefinition:
    return ControlDefinition(
        owner,
        1,
        ControlKind.TEXT_AREA,
        ControlState.VISIBLE | ControlState.ENABLED,
        20,
        1,
        0,
        0,
        FULL_BOUNDS,
        "",
        "",
        content,
    )


def _complete_menu(scene, owner):
    scene.define_region(_region(owner))
    scene.define_control(_control(owner, 1, ControlKind.MENU_BAR))
    scene.define_control(
        _control(
            owner,
            2,
            ControlKind.MENU,
            parent=1,
            label="File",
            state=(
                ControlState.VISIBLE
                | ControlState.ENABLED
                | ControlState.OPEN
                | ControlState.SELECTED
            ),
        )
    )
    scene.define_control(
        _control(
            owner,
            3,
            ControlKind.MENU_ITEM,
            parent=2,
            label="New note",
            shortcut="Ctrl+N",
        )
    )
    scene.define_control(
        _control(
            owner,
            4,
            ControlKind.MENU_SEPARATOR,
            parent=2,
            order=1,
            state=ControlState.VISIBLE,
        )
    )
    scene.define_control(
        _control(
            owner,
            5,
            ControlKind.MENU_ITEM,
            parent=2,
            order=2,
            label="Close",
            shortcut="Ctrl+W",
        )
    )


def test_semantic_menu_is_accounted_frozen_and_replaced_as_control_state():
    clock, ledger, owner, scene = _domain()
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    _complete_menu(scene, owner)
    _install(clock, scene, CommitDisposition.COMMIT)

    hidden = scene.state.hidden
    assert hidden is not None
    owner_scene = hidden.owners[owner.owner_id]
    assert owner_scene.usage.objects == 5
    assert owner_scene.usage.utf8_bytes == len(
        "FileNew noteCtrl+NCloseCtrl+W".encode("utf-8")
    )
    assert ledger.require_live(owner).high_water.control == 5
    with pytest.raises(TypeError):
        owner_scene.controls[6] = owner_scene.controls[5]

    _begin(clock, scene, 3, RetainedMode.REPLACE_CONTINUE)
    _install(clock, scene, CommitDisposition.COMMIT_AND_REVEAL)
    assert scene.require_interactable_control(owner, 2).label == "File"
    assert scene.require_interactable_control(owner, 3).label == "New note"
    with pytest.raises(SceneModelError, match="not activatable"):
        scene.require_interactable_control(owner, 1)
    _begin(clock, scene, 4, RetainedMode.DELTA)
    current = scene.state.active.owners[owner.owner_id].controls[5]
    scene.replace_control(replace(current, state=current.state | ControlState.CHECKED))
    _install(clock, scene, CommitDisposition.COMMIT)
    assert scene.state.active.owners[owner.owner_id].controls[5].state & ControlState.CHECKED
    exact_usage = scene.state.active.owners[owner.owner_id].usage

    _begin(clock, scene, 5, RetainedMode.DELTA)
    menu = scene.state.active.owners[owner.owner_id].controls[2]
    scene.replace_control(replace(menu, state=menu.state & ~ControlState.OPEN))
    _install(clock, scene, CommitDisposition.COMMIT)
    assert scene.require_interactable_control(owner, 2).label == "File"
    with pytest.raises(SceneModelError, match="closed menu"):
        scene.require_interactable_control(owner, 3)

    _begin(clock, scene, 6, RetainedMode.DELTA)
    current = scene.state.active.owners[owner.owner_id].controls[5]
    with pytest.raises(SceneModelError, match="only the control state"):
        scene.replace_control(replace(current, label="Changed"))
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)
    assert scene.state.active.owners[owner.owner_id].usage == exact_usage
    assert scene.state.active.owners[owner.owner_id].controls[5].label == "Close"

    _begin(clock, scene, 7, RetainedMode.DELTA)
    current = scene.state.active.owners[owner.owner_id].controls[5]
    with pytest.raises(SceneModelError, match="only the control state"):
        scene.replace_control(replace(current, order=current.order + 1))
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)
    assert scene.state.active.owners[owner.owner_id].usage == exact_usage


def test_control_tree_rejects_wrong_parent_duplicate_order_and_two_open_menus():
    clock, _, owner, scene = _domain()
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_control(owner, 1, ControlKind.MENU_BAR))
    with pytest.raises(SceneModelError) as wrong_parent:
        scene.define_control(
            _control(owner, 2, ControlKind.MENU_ITEM, parent=1, label="Impossible")
        )
    assert wrong_parent.value.code is SceneErrorCode.GRAPH
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)

    _begin(clock, scene, 3, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_control(owner, 1, ControlKind.MENU_BAR))
    open_state = ControlState.VISIBLE | ControlState.ENABLED | ControlState.OPEN
    scene.define_control(
        _control(owner, 2, ControlKind.MENU, parent=1, order=0, label="File", state=open_state)
    )
    scene.define_control(
        _control(owner, 3, ControlKind.MENU, parent=1, order=1, label="Edit", state=open_state)
    )
    with pytest.raises(SceneModelError, match="multiple open menus"):
        scene.prepare_commit(CommitDisposition.COMMIT)
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)

    _begin(clock, scene, 4, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_control(owner, 1, ControlKind.MENU_BAR))
    scene.define_control(
        _control(owner, 2, ControlKind.MENU, parent=1, order=0, label="File")
    )
    scene.define_control(
        _control(owner, 3, ControlKind.MENU, parent=1, order=0, label="Edit")
    )
    with pytest.raises(SceneModelError, match="sibling order is duplicated"):
        scene.prepare_commit(CommitDisposition.COMMIT)
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)


def test_tabset_uses_the_control_graph_and_has_one_selected_tab() -> None:
    clock, _, owner, scene = _domain(control_collections=True)

    def tabset(control_id: int = 1) -> ControlDefinition:
        return ControlDefinition(
            owner,
            control_id,
            ControlKind.TABSET,
            ControlState.VISIBLE | ControlState.ENABLED,
            20,
            1,
            0,
            0,
            FULL_BOUNDS,
            "",
            "",
        )

    def tab(control_id: int, order: int, *, selected: bool) -> ControlDefinition:
        state = ControlState.VISIBLE | ControlState.ENABLED
        if selected:
            state |= ControlState.SELECTED
        return ControlDefinition(
            owner,
            control_id,
            ControlKind.TAB,
            state,
            0,
            1,
            1,
            order,
            None,
            f"Tab {order}",
            "",
        )

    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(tabset())
    scene.define_control(tab(2, 0, selected=True))
    scene.define_control(tab(3, 1, selected=True))
    with pytest.raises(SceneModelError, match="multiple selected tabs"):
        scene.prepare_commit(CommitDisposition.COMMIT)
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)

    _begin(clock, scene, 3, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(tabset())
    scene.define_control(tab(2, 0, selected=True))
    scene.define_control(tab(3, 1, selected=False))
    scene.define_control(
        replace(
            _text_area(owner, _text_area_content(1, ("body",))),
            control_id=4,
            z_order=21,
        )
    )
    _install(clock, scene, CommitDisposition.COMMIT)
    _begin(clock, scene, 4, RetainedMode.REPLACE_CONTINUE)
    _install(clock, scene, CommitDisposition.COMMIT_AND_REVEAL)
    assert scene.require_interactable_control(owner, 2).label == "Tab 0"
    assert set(scene.state.active.owners[owner.owner_id].controls) == {1, 2, 3, 4}
    assert scene.state.active.owners[owner.owner_id].usage.objects == 5


def test_controls_and_graphical_objects_share_the_declared_object_quota():
    clock, _, owner, scene = _domain(object_quota=2, object_capacity=2)
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_control(owner, 1, ControlKind.MENU_BAR))
    scene.define_object(
        ObjectDefinition(
            owner=owner,
            object_id=1,
            region_id=1,
            parent_object_id=0,
            bounds=ObjectBounds(0, 0, 24, 12),
            z_order=0,
            visible=True,
            body=GlyphRunBody(
                RGBA(255, 255, 255, 255),
                RGBA(0, 0, 0, 255),
                0,
                "",
            ),
        )
    )
    with pytest.raises(SceneModelError) as exhausted:
        scene.define_control(
            _control(owner, 2, ControlKind.MENU, parent=1, label="File")
        )
    assert exhausted.value.code is SceneErrorCode.QUOTA


def test_semantic_items_consume_the_existing_object_quota() -> None:
    clock, _, owner, scene = _domain(
        object_quota=2,
        object_capacity=4,
        control_collections=True,
    )
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    with pytest.raises(SceneModelError) as exhausted:
        scene.define_control(_text_area(owner, _text_area_content(1)))
    assert exhausted.value.code is SceneErrorCode.QUOTA


def test_text_content_replacement_requires_a_newer_content_revision() -> None:
    clock, _, owner, scene = _domain(control_collections=True)
    initial = _text_area_content(7)

    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_text_area(owner, initial))
    _install(clock, scene, CommitDisposition.COMMIT)

    stale_change = replace(
        initial,
        items=(initial.items[0], replace(initial.items[1], text="changed")),
    )
    _begin(clock, scene, 3, RetainedMode.REPLACE_CONTINUE)
    with pytest.raises(SceneModelError, match="newer content revision"):
        scene.replace_control(_text_area(owner, stale_change))
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)

    newer = replace(stale_change, content_revision=8)
    _begin(clock, scene, 4, RetainedMode.REPLACE_CONTINUE)
    scene.replace_control(_text_area(owner, newer))
    _install(clock, scene, CommitDisposition.COMMIT)
    hidden = scene.state.hidden
    assert hidden is not None
    assert hidden.owners[owner.owner_id].controls[1].content == newer


def _text_grid(owner) -> ControlDefinition:
    content = SemanticTextContent(
        9,
        2,
        2,
        0,
        0,
        2,
        2,
        SemanticContentFlag.READ_ONLY,
        2,
        0,
        0,
        0,
        (
            SemanticTextItem(
                1, 0, 0, 1, 2,
                SemanticTextRole.COLUMN_HEADER,
                SemanticTextState(0),
                "Mo Tu",
            ),
            SemanticTextItem(
                2, 1, 0, 1, 1,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "1",
            ),
            SemanticTextItem(
                3, 1, 1, 1, 1,
                SemanticTextRole.CONTENT,
                SemanticTextState.UNAVAILABLE,
                "2",
            ),
        ),
    )
    return ControlDefinition(
        owner,
        1,
        ControlKind.TEXT_GRID,
        ControlState.VISIBLE | ControlState.ENABLED,
        20,
        1,
        0,
        0,
        FULL_BOUNDS,
        "",
        "",
        content,
    )


def _revealed(control_factory):
    clock, _, owner, scene = _domain(control_collections=True)
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(control_factory(owner))
    _install(clock, scene, CommitDisposition.COMMIT)
    _begin(clock, scene, 3, RetainedMode.REPLACE_CONTINUE)
    _install(clock, scene, CommitDisposition.COMMIT_AND_REVEAL)
    return clock, owner, scene


def _position(scene, owner, **changes):
    values = {
        "grid_allowed": True,
        "content_revision": 7,
        "item_key": 2,
        "scalar_offset": 6,
    }
    values.update(changes)
    return scene.require_text_position(owner, 1, **values)


def test_text_area_positions_name_exact_carried_content() -> None:
    _, owner, scene = _revealed(lambda owner: _text_area(owner, _text_area_content(7)))

    assert _position(scene, owner).text == "second"
    assert _position(scene, owner, grid_allowed=False, scalar_offset=0).text == "second"
    assert scene.require_text_control(owner, 1, grid_allowed=False).kind is (
        ControlKind.TEXT_AREA
    )

    for changes, code, match in (
        ({"scalar_offset": 7}, SceneErrorCode.BOUNDS, "outside its row"),
        ({"content_revision": 6}, SceneErrorCode.STATE, "superseded"),
        ({"item_key": 3}, SceneErrorCode.MISSING_ID, "not carried"),
    ):
        with pytest.raises(SceneModelError, match=match) as refused:
            _position(scene, owner, **changes)
        assert refused.value.code is code


def test_text_positions_require_a_revealed_enabled_text_root() -> None:
    clock, _, owner, scene = _domain(control_collections=True)
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_text_area(owner, _text_area_content(7)))
    _install(clock, scene, CommitDisposition.COMMIT)
    with pytest.raises(SceneModelError, match="not visible"):
        _position(scene, owner)

    disabled = replace(
        _text_area(owner, _text_area_content(7)),
        state=ControlState.VISIBLE,
    )
    _, owner, hidden_scene = _revealed(lambda _owner: replace(disabled, owner=_owner))
    with pytest.raises(SceneModelError, match="hidden or disabled"):
        _position(hidden_scene, owner)
    with pytest.raises(SceneModelError, match="hidden or disabled"):
        hidden_scene.require_text_control(owner, 1, grid_allowed=True)


def test_grid_positions_name_only_selectable_content_items() -> None:
    _, owner, scene = _revealed(_text_grid)
    grid = {"content_revision": 9, "scalar_offset": 0}

    assert _position(scene, owner, **grid).text == "1"
    assert scene.require_text_control(owner, 1, grid_allowed=True).kind is (
        ControlKind.TEXT_GRID
    )
    with pytest.raises(SceneModelError, match="does not accept"):
        scene.require_text_control(owner, 1, grid_allowed=False)
    with pytest.raises(SceneModelError, match="does not accept"):
        _position(scene, owner, grid_allowed=False, **grid)
    for changes in (
        {"scalar_offset": 1},
        {"item_key": 1},
        {"item_key": 3},
    ):
        with pytest.raises(SceneModelError, match="selectable content item"):
            _position(scene, owner, **{**grid, **changes})


def test_control_values_enforce_renderer_owned_child_geometry_and_clean_text():
    owner = OwnerIdentity(SESSION_ID, EPOCH, 7, 2)
    with pytest.raises(ValueError, match="renderer-owned geometry"):
        replace(
            _control(owner, 2, ControlKind.MENU, parent=1, label="File"),
            bounds=FULL_BOUNDS,
        )
    with pytest.raises(ValueError, match="control character"):
        _control(owner, 2, ControlKind.MENU, parent=1, label="Fi\tle")
    with pytest.raises(ValueError, match="requires no label|carries no label"):
        _control(
            owner,
            2,
            ControlKind.MENU_SEPARATOR,
            parent=1,
            label="wrong",
            state=ControlState.VISIBLE,
        )


def _document(owner, content, *, control_id: int = 1) -> ControlDefinition:
    return ControlDefinition(
        owner=owner,
        control_id=control_id,
        kind=ControlKind.DOCUMENT,
        state=ControlState.VISIBLE | ControlState.ENABLED,
        z_order=0,
        region_id=1,
        parent_control_id=0,
        order=0,
        bounds=ObjectBounds(0, 0, 24, 6),
        label="",
        shortcut="",
        content=content,
    )


def _document_content(revision: int, *texts: str) -> DocumentContent:
    return DocumentContent(
        revision,
        DocumentFlag(0),
        tuple(
            DocumentBlock(index + 1, BlockKind.PARAGRAPH, text, rows_before=1 if index else 0)
            for index, text in enumerate(texts)
        ),
    )


def test_a_document_needs_the_documents_feature() -> None:
    clock, _, owner, scene = _domain(control_collections=True)
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    with pytest.raises(SceneModelError) as refused:
        scene.define_control(_document(owner, _document_content(1, "one")))
    assert refused.value.code is SceneErrorCode.FEATURE


def test_a_document_and_each_carried_block_take_an_object_slot() -> None:
    clock, ledger, owner, scene = _domain(
        object_quota=3, object_capacity=4, control_collections=True, documents=True
    )
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    with pytest.raises(SceneModelError) as exhausted:
        scene.define_control(_document(owner, _document_content(1, "one", "two", "three")))
    assert exhausted.value.code is SceneErrorCode.QUOTA
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)
    _begin(clock, scene, 3, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_document(owner, _document_content(1, "one", "two")))
    _install(clock, scene, CommitDisposition.COMMIT)
    usage = scene.state.hidden.owners[owner.owner_id].usage
    assert usage.objects == 3
    assert usage.utf8_bytes == len("onetwo")


def test_document_content_replacement_requires_a_newer_content_revision() -> None:
    clock, _, owner, scene = _domain(control_collections=True, documents=True)
    _begin(clock, scene, 2, RetainedMode.REPLACE_START)
    scene.define_region(_region(owner))
    scene.define_control(_document(owner, _document_content(4, "one", "two")))
    _install(clock, scene, CommitDisposition.COMMIT)

    _begin(clock, scene, 3, RetainedMode.REPLACE_CONTINUE)
    with pytest.raises(SceneModelError, match="newer content revision"):
        scene.replace_control(_document(owner, _document_content(4, "one", "later")))
    rejected = scene.reject()
    clock.settle_result(rejected.transaction_id)

    newer = _document_content(5, "one", "later")
    _begin(clock, scene, 4, RetainedMode.REPLACE_CONTINUE)
    scene.replace_control(_document(owner, newer))
    _install(clock, scene, CommitDisposition.COMMIT)
    assert scene.state.hidden.owners[owner.owner_id].controls[1].content == newer

