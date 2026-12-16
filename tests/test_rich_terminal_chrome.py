# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Wire, model, view, and compositor tests for SCROLLBAR, DIVIDER, inline scrollbars, and status inset."""

from __future__ import annotations

from dataclasses import replace
import json
import struct

import pytest

from display import VirtualTerminal
from rich_terminal.appearance import FLOWING_APPEARANCE, REFERENCE_APPEARANCE
from rich_terminal.retained_model import (
    OwnerIdentity,
    OwnerLedger,
    OwnerQuotas,
    RetainedFeature,
    RetainedPolicy,
)
from rich_terminal.retained_resources import RetainedResourceStore
from rich_terminal.retained_scene import (
    ChromeOrientation,
    CommitDisposition,
    ControlState,
    DividerBody,
    ObjectBounds,
    ObjectDefinition,
    ObjectKind,
    RegionDefinition,
    RetainedMode,
    RetainedSceneModel,
    SceneErrorCode,
    SceneModelError,
    ScrollbarBody,
    StatusSeverity,
)
from rich_terminal.retained_view import (
    DisplayScope,
    DividerDraw,
    DocumentDraw,
    ItemViewDraw,
    RetainedDrawPlane,
    RetainedRegionDraw,
    ScrollbarDraw,
    StatusFieldDraw,
    TextAreaDraw,
    TextGridDraw,
    retained_draw_order,
)
from rich_terminal.retained_wire import (
    DIVIDER_BODY_TAG,
    ObjectWireDefinition,
    RetainedCaps,
    RetainedWireError,
    SCROLLBAR_BODY_TAG,
    decode_object_definition,
    decode_ret_caps,
    encode_object_definition,
    encode_object_replace,
    encode_ret_caps,
)
from rich_terminal.semantic_content import (
    SemanticContentFlag,
    SemanticTextContent,
    SemanticTextItem,
    SemanticTextRole,
    SemanticTextState,
)
from rich_terminal.semantic_documents import BlockKind, DocumentBlock, DocumentContent, DocumentFlag
from rich_terminal.semantic_items import (
    ItemColumn,
    ItemColumnKind,
    ItemField,
    ItemRole,
    ItemState,
    ItemViewContent,
    ItemViewFlag,
    ItemViewRole,
    ViewItem,
)
from rich_terminal.update_authority import (
    TerminalGeometry,
    TerminalUpdateAuthority,
    TransactionFamily,
)


def _policy(features=RetainedFeature.CORE | RetainedFeature.CHROME, **overrides):
    kwargs = dict(
        features=features,
        max_owner_records=2,
        max_live_owners=2,
        max_regions=6,
        max_resources=0,
        max_objects=16,
        max_series=0,
        max_operations_per_transaction=16,
        max_resource_chunk_bytes=0,
        max_retained_transaction_bytes=4096,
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
        total_utf8_bytes=0,
        client_to_terminal_max_payload=1024,
        terminal_to_client_max_payload=64,
        base_max_transaction_bytes=4096,
    )
    kwargs.update(overrides)
    return RetainedPolicy(**kwargs)


def test_scrollbar_and_divider_wire_match_byte_oracles():
    sb = ObjectWireDefinition(
        7, 2, 11, 3, 0, ObjectBounds(19, 1, 1, 18), 5, True,
        ScrollbarBody(ChromeOrientation.VERTICAL, 120, 30, 18, True),
    )
    expected_sb = (
        struct.pack("<QQQHHiQQiiII", 7, 2, 11, int(ObjectKind.SCROLLBAR), 1, 5, 3, 0, 19, 1, 1, 18)
        + struct.pack("<IHHIIII", SCROLLBAR_BODY_TAG, 1, 0x02, 120, 30, 18, 0)
    )
    assert len(expected_sb) == 88
    assert encode_object_definition(sb) == expected_sb
    assert encode_object_replace(sb) == expected_sb
    assert decode_object_definition(expected_sb) == sb

    dv = ObjectWireDefinition(
        7, 2, 12, 3, 0, ObjectBounds(0, 10, 40, 1), 1, True,
        DividerBody(ChromeOrientation.HORIZONTAL, True),
    )
    expected_dv = (
        struct.pack("<QQQHHiQQiiII", 7, 2, 12, int(ObjectKind.DIVIDER), 1, 1, 3, 0, 0, 10, 40, 1)
        + struct.pack("<IHHQ", DIVIDER_BODY_TAG, 1, 0x03, 0)
    )
    assert len(expected_dv) == 80
    assert encode_object_definition(dv) == expected_dv
    assert encode_object_replace(dv) == expected_dv
    assert decode_object_definition(expected_dv) == dv


def test_scrollbar_and_divider_wire_reject_malformed_fields():
    sb_raw = bytearray(encode_object_definition(ObjectWireDefinition(
        1, 1, 1, 1, 0, ObjectBounds(0, 0, 1, 10), 0, True,
        ScrollbarBody(ChromeOrientation.VERTICAL, 40, 10, 10, False),
    )))
    for offset, fmt, val in (
        (64, "<I", 0),       # bad tag
        (68, "<H", 2),       # bad version
        (70, "<H", 0x04),    # reserved flag
        (76, "<I", 31),      # offset > total - visible
        (80, "<I", 0),       # visible == 0 when total > 0
        (84, "<I", 1),       # non-zero reserved
    ):
        bad = bytearray(sb_raw)
        struct.pack_into(fmt, bad, offset, val)
        with pytest.raises(RetainedWireError):
            decode_object_definition(bad)
    for bad in (sb_raw[:-1], sb_raw + b"\0"):
        with pytest.raises(RetainedWireError):
            decode_object_definition(bad)

    dv_raw = bytearray(encode_object_definition(ObjectWireDefinition(
        1, 1, 2, 1, 0, ObjectBounds(10, 0, 1, 10), 0, True,
        DividerBody(ChromeOrientation.VERTICAL, False),
    )))
    for offset, fmt, val in (
        (64, "<I", 0),       # bad tag
        (68, "<H", 2),       # bad version
        (70, "<H", 0x04),    # reserved flag
        (72, "<Q", 1),       # reserved
    ):
        bad = bytearray(dv_raw)
        struct.pack_into(fmt, bad, offset, val)
        with pytest.raises(RetainedWireError):
            decode_object_definition(bad)
    for bad in (dv_raw[:-1], dv_raw + b"\0"):
        with pytest.raises(RetainedWireError):
            decode_object_definition(bad)


def test_chrome_policy_and_scene_feature_gating():
    # Zero UTF-8 capacity is valid for CORE | CHROME.
    p = _policy()
    assert p.total_utf8_bytes == 0
    with pytest.raises(ValueError, match="object capacity"):
        _policy(max_objects=0)
    with pytest.raises(ValueError, match="88-byte inbound payload"):
        _policy(client_to_terminal_max_payload=80)
    caps = RetainedCaps(RetainedFeature.CORE | RetainedFeature.CHROME, 1, 1, 1, 0, 8, 0, 8, 0, 4096, 0)
    assert decode_ret_caps(encode_ret_caps(caps)) == caps
    with pytest.raises(ValueError, match="reserved"):
        replace(caps, features=RetainedFeature.CORE | (1 << 19))

    # Scene rejects SCROLLBAR/DIVIDER when CHROME is absent.
    from tests.test_rich_terminal_pane_model import OWNER, begin, domain, install, regions

    def _run_scene(features):
        policy = _policy(features=features)
        clock, _owners, scene = domain(selected_policy=policy, utf8_quota=0)
        begin(clock, scene)
        scene.define_region(regions()[0])
        scene.define_object(ObjectDefinition(
            OWNER, 1, 1, 0, ObjectBounds(39, 0, 1, 20), 0, True,
            ScrollbarBody(ChromeOrientation.VERTICAL, 100, 20, 20, True),
        ))
        scene.define_object(ObjectDefinition(
            OWNER, 2, 1, 0, ObjectBounds(10, 0, 1, 20), 0, True,
            DividerBody(ChromeOrientation.VERTICAL, False),
        ))
        install(clock, scene, CommitDisposition.COMMIT)
        begin(clock, scene, 3, RetainedMode.REPLACE_CONTINUE)
        install(clock, scene)
        return scene

    with pytest.raises(SceneModelError) as exc:
        _run_scene(RetainedFeature.CORE)
    assert exc.value.code is SceneErrorCode.FEATURE
    scene = _run_scene(RetainedFeature.CORE | RetainedFeature.CHROME)
    objs = scene.state.active.owners[OWNER.owner_id].objects
    assert objs[1].kind is ObjectKind.SCROLLBAR
    assert objs[2].kind is ObjectKind.DIVIDER


def test_pygame_scrollbar_divider_inline_and_status_inset():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from session_viewer import compose_terminal_frame_changes, compose_terminal_frame_result

    pygame.font.init()
    font = pygame.font.Font(None, 16)

    def _plane(*draws):
        region = RetainedRegionDraw(1, 1, 1, 0, 0, 30, 12, 0, 0, 30, 12, 0, True, retained_draw_order(draws))
        return RetainedDrawPlane(True, True, (region,))

    for appearance in (REFERENCE_APPEARANCE, FLOWING_APPEARANCE):
        # 1. Scrollbar & Divider clip strictly to footprint and match incremental repaint.
        sb = ScrollbarDraw(1, 0, ObjectBounds(20, 1, 1, 10), ChromeOrientation.VERTICAL, 80, 20, 10, True)
        dv = DividerDraw(2, 0, ObjectBounds(10, 1, 1, 10), ChromeOrientation.VERTICAL, False)
        hdv = DividerDraw(3, 0, ObjectBounds(0, 11, 20, 1), ChromeOrientation.HORIZONTAL, True)
        surface = pygame.Surface((240, 144))
        surface.fill((63, 22, 97))
        before = surface.copy()
        clip = pygame.Rect(75, 10, 110, 130)
        surface.set_clip(clip)
        res = composite_draw_plane_result(pygame, surface, _plane(sb, dv, hdv), font, 8, 12, appearance=appearance)
        assert surface.get_clip() == clip
        assert not res.hit_targets
        footprints = (pygame.Rect(160, 12, 8, 120), pygame.Rect(80, 12, 8, 120), pygame.Rect(0, 132, 160, 12))
        changed = 0
        for y in range(144):
            for x in range(240):
                if surface.get_at((x, y)) != before.get_at((x, y)):
                    changed += 1
                    assert clip.collidepoint(x, y) and any(fp.collidepoint(x, y) for fp in footprints)
        assert changed

        # 2. Inline scrollbar on overflowing TextArea, ItemView, TextGrid, Document —
        #    suppressed cleanly when an external adjacent ScrollbarDraw is present,
        #    with bit-exact incremental repaint parity.
        ta_content = SemanticTextContent(
            content_revision=1, rows=30, columns=15,
            viewport_row=5, viewport_column=0, viewport_rows=8, viewport_columns=15,
            flags=SemanticContentFlag(0),
            primary_key=6, primary_offset=0, anchor_key=6, anchor_offset=0,
            items=tuple(
                SemanticTextItem(i + 1, i, 0, 1, 15, SemanticTextRole.CONTENT, SemanticTextState(0), f"line {i}")
                for i in range(5, 13)
            ),
        )
        ta = TextAreaDraw(10, ControlState.VISIBLE | ControlState.ENABLED | ControlState.SELECTED, 0, 0, ObjectBounds(1, 1, 15, 8), ta_content)
        ta_no_overflow = replace(ta, content=replace(ta_content, rows=8, columns=15, viewport_row=0, primary_key=1, anchor_key=1, items=tuple(
            SemanticTextItem(i + 1, i, 0, 1, 15, SemanticTextRole.CONTENT, SemanticTextState(0), f"line {i}")
            for i in range(8)
        )))
        ext_sb = ScrollbarDraw(11, 0, ObjectBounds(16, 1, 1, 8), ChromeOrientation.VERTICAL, 30, 5, 8, True)

        s_over = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(ta), font, 8, 12, appearance=appearance).surface
        s_ext = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(ta, ext_sb), font, 8, 12, appearance=appearance).surface
        s_fit = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(ta_no_overflow), font, 8, 12, appearance=appearance).surface
        right_strip = pygame.Rect(16 * 8 - 6, 12, 5, 96)
        # Overflowing TextArea without external scrollbar paints an inline scrollbar;
        # adding an adjacent external ScrollbarDraw suppresses it back to the no-overflow strip.
        assert pygame.image.tobytes(s_over.subsurface(right_strip), "RGBA") != pygame.image.tobytes(s_fit.subsurface(right_strip), "RGBA")
        assert pygame.image.tobytes(s_ext.subsurface(right_strip), "RGBA") == pygame.image.tobytes(s_fit.subsurface(right_strip), "RGBA")

        # Incremental repaint matches full repaint when toggling the adjacent external scrollbar.
        terminal = VirtualTerminal(cols=30, rows=12)
        glyph_cache = {}
        prev = None
        for plane in (_plane(ta), _plane(ta, ext_sb), _plane(ta, replace(ext_sb, offset=15)), _plane(ta)):
            inc = compose_terminal_frame_changes(
                pygame, terminal, font, 8, 12, retained_plane=plane,
                show_cursor=False, previous=prev, appearance=appearance, glyph_cache=glyph_cache,
            )
            full = compose_terminal_frame_result(
                pygame, terminal, font, 8, 12, retained_plane=plane,
                show_cursor=False, appearance=appearance,
            )
            assert pygame.image.tobytes(inc.surface, "RGBA") == pygame.image.tobytes(full.surface, "RGBA")
            prev = inc

        # ItemView & Document inline scrollbars also render on overflow.
        iv = ItemViewDraw(
            20, ControlState.VISIBLE | ControlState.ENABLED, 0, 0, ObjectBounds(1, 1, 15, 6),
            ItemViewContent(
                content_revision=1, role=ItemViewRole.LIST, flags=ItemViewFlag(0),
                columns=(ItemColumn(ItemColumnKind.TEXT, ""),),
                item_total=25, viewport_first=3, viewport_count=6,
                items=tuple(ViewItem(i + 1, 0, i, 0, ItemState(0), ItemRole.ITEM, (ItemField(f"item {i}"),)) for i in range(3, 9)),
            ),
        )
        iv_fit = replace(iv, content=ItemViewContent(
            content_revision=1, role=ItemViewRole.LIST, flags=ItemViewFlag(0),
            columns=(ItemColumn(ItemColumnKind.TEXT, ""),),
            item_total=6, viewport_first=0, viewport_count=6,
            items=tuple(ViewItem(i + 1, 0, i, 0, ItemState(0), ItemRole.ITEM, (ItemField(f"item {i}"),)) for i in range(6)),
        ))
        s_iv_over = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(iv), font, 8, 12, appearance=appearance).surface
        s_iv_fit = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(iv_fit), font, 8, 12, appearance=appearance).surface
        iv_strip = pygame.Rect(16 * 8 - 6, 12, 5, 72)
        assert pygame.image.tobytes(s_iv_over.subsurface(iv_strip), "RGBA") != pygame.image.tobytes(s_iv_fit.subsurface(iv_strip), "RGBA")

        doc = DocumentDraw(
            30, ControlState.VISIBLE | ControlState.ENABLED, 0, 0, ObjectBounds(1, 1, 15, 4),
            DocumentContent(
                content_revision=1, flags=DocumentFlag(0), viewport_row=1,
                blocks=(DocumentBlock(1, BlockKind.PARAGRAPH, "word " * 30),),
            ),
        )
        doc_fit = DocumentDraw(
            30, ControlState.VISIBLE | ControlState.ENABLED, 0, 0, ObjectBounds(1, 1, 15, 4),
            DocumentContent(
                content_revision=1, flags=DocumentFlag(0), viewport_row=0,
                blocks=(DocumentBlock(1, BlockKind.PARAGRAPH, "short"),),
            ),
        )
        s_doc_over = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(doc), font, 8, 12, appearance=appearance).surface
        s_doc_fit = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(doc_fit), font, 8, 12, appearance=appearance).surface
        doc_strip = pygame.Rect(16 * 8 - 6, 12, 5, 48)
        assert pygame.image.tobytes(s_doc_over.subsurface(doc_strip), "RGBA") != pygame.image.tobytes(s_doc_fit.subsurface(doc_strip), "RGBA")

        # 3. StatusField right inner text inset prevents text from touching right edge
        #    while still painting full background across the slot.
        sf = StatusFieldDraw(
            40, 0, ObjectBounds(1, 2, 10, 1), "", "WWWWWWWWWWWWWWWW", 0,
            StatusSeverity.NEUTRAL, False,
        )
        s_sf = composite_draw_plane_result(pygame, pygame.Surface((240, 144)), _plane(sf), font, 8, 12, appearance=appearance).surface
        bg = appearance.channel if appearance.flowing else (18, 23, 31)
        # Rightmost 4 pixels (cell_w // 2 = 4) of the 80px status slot stay clean background.
        for x in range(8 + 80 - 4, 8 + 80):
            for y in range(24, 36):
                assert s_sf.get_at((x, y))[:3] == bg


def test_shared_session_wire_roundtrips_scrollbar_and_divider_full_and_delta() -> None:
    from shared.session import TerminalCell, TerminalDisplayOffer, TerminalSnapshot
    from shared_session import (
        display_offer_from_wire,
        display_offer_to_wire,
        retained_draw_plane_from_wire,
        retained_draw_plane_to_wire,
    )

    sb = ScrollbarDraw(
        51, 1, ObjectBounds(11, 1, 1, 10), ChromeOrientation.VERTICAL, 40, 5, 10, True,
        (ObjectBounds(0, 0, 20, 12),),
    )
    div = DividerDraw(
        52, 0, ObjectBounds(12, 1, 1, 10), ChromeOrientation.VERTICAL, False,
        (ObjectBounds(0, 0, 20, 12),),
    )
    def _wire_plane(*draws):
        return RetainedDrawPlane(
            True, True, (RetainedRegionDraw(1, 1, 1, 0, 0, 20, 12, 0, 0, 20, 12, 0, True, tuple(draws)),)
        )

    plane = _wire_plane(div, sb)
    wire = retained_draw_plane_to_wire(plane)
    assert wire["regions"][0]["draws"][0] == {
        "kind": "divider",
        "object_id": 52,
        "z_order": 0,
        "bounds": [12, 1, 1, 10],
        "parent_bounds": [[0, 0, 20, 12]],
        "orientation": 0,
        "emphasized": False,
    }
    assert wire["regions"][0]["draws"][1] == {
        "kind": "scrollbar",
        "object_id": 51,
        "z_order": 1,
        "bounds": [11, 1, 1, 10],
        "parent_bounds": [[0, 0, 20, 12]],
        "orientation": 0,
        "total": 40,
        "offset": 5,
        "visible": 10,
        "focused": True,
    }
    assert retained_draw_plane_from_wire(json.loads(json.dumps(wire))) == plane

    # Delta offer updates only the scrolled scrollbar while keeping the divider.
    cell = TerminalCell(" ", (255, 255, 255), (0, 0, 0), 0)
    snap = TerminalSnapshot(20, 12, ((cell,) * 20,) * 12, 0, 0, False, False)
    offer1 = TerminalDisplayOffer(1, DisplayScope(1, 1, 1, 1, 0, 1, 1), snap, plane)
    plane2 = _wire_plane(div, replace(sb, offset=9, focused=False))
    offer2 = TerminalDisplayOffer(2, DisplayScope(1, 1, 1, 2, 0, 2, 2), snap, plane2)
    delta_wire = display_offer_to_wire(offer2, base=offer1)
    assert [d["kind"] for d in delta_wire["retained"]["regions"][0]["changed"]] == ["scrollbar"]
    assert display_offer_from_wire(json.loads(json.dumps(delta_wire)), base=offer1) == offer2

    # Invalid orientation or unknown fields are rejected strictly.
    bad = json.loads(json.dumps(wire))
    bad["regions"][0]["draws"][1]["orientation"] = 2
    with pytest.raises((TypeError, ValueError)):
        retained_draw_plane_from_wire(bad)
    bad2 = json.loads(json.dumps(wire))
    bad2["regions"][0]["draws"][0]["extra"] = 1
    with pytest.raises(ValueError):
        retained_draw_plane_from_wire(bad2)


def test_region_ground_flag_wire_scene_view_and_partial_repaint() -> None:
    import pygame
    from rich_terminal.pygame_view import composite_draw_plane_result, opaque_cell_coverage
    from rich_terminal.retained_wire import (
        RegionWireDefinition,
        decode_region_definition,
        encode_region_definition,
    )
    from session_viewer import compose_terminal_frame_changes, compose_terminal_frame_result
    from shared_session import retained_draw_plane_from_wire, retained_draw_plane_to_wire

    # Wire: bit 3 (0x08) sets ground; bit 4 (0x10) is reserved.
    reg_w = RegionWireDefinition(1, 1, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, 0x9)
    assert reg_w.visible and reg_w.ground and not reg_w.clipped and not reg_w.modal
    assert decode_region_definition(encode_region_definition(reg_w)) == reg_w
    with pytest.raises(ValueError):
        RegionWireDefinition(1, 1, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, 0x10)

    # Scene: GROUND requires RetainedFeature.CHROME.
    from tests.test_rich_terminal_pane_model import OWNER, begin, domain, install

    clock0, _owners0, no_chrome = domain(selected_policy=_policy(features=RetainedFeature.CORE), utf8_quota=0)
    begin(clock0, no_chrome)
    with pytest.raises(SceneModelError) as exc:
        no_chrome.define_region(
            RegionDefinition(OWNER, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, True, False, 0, ground=True)
        )
    assert exc.value.code is SceneErrorCode.FEATURE

    clock1, _owners1, scene = domain(selected_policy=_policy(features=RetainedFeature.CORE | RetainedFeature.CHROME), utf8_quota=0)
    begin(clock1, scene)
    scene.define_region(
        RegionDefinition(OWNER, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, True, False, 0, ground=True)
    )
    install(clock1, scene, CommitDisposition.COMMIT)
    begin(clock1, scene, 3, RetainedMode.REPLACE_CONTINUE)
    install(clock1, scene)
    projected = scene.state.active.owners[OWNER.owner_id].regions[1]
    assert projected.ground is True

    # Shared wire preserves ground=True and opaque_cell_coverage covers the viewport.
    plane_ground = RetainedDrawPlane(
        True, True, (RetainedRegionDraw(1, 1, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, False, (), ground=True),)
    )
    wire = retained_draw_plane_to_wire(plane_ground)
    assert wire["regions"][0]["ground"] is True
    assert retained_draw_plane_from_wire(json.loads(json.dumps(wire))) == plane_ground

    pygame.init()
    font = pygame.font.SysFont("monospace", 12)
    cov = opaque_cell_coverage(pygame, plane_ground, 20, 12, 8, 12)
    assert all(cov)

    # Painting a GROUND region overwrites vivid CELL blue with the appearance surface,
    # and toggling ground or removing a draw inside it matches full repaint bit-for-bit.
    terminal = VirtualTerminal(20, 12)
    terminal.write(b"\x1b[48;5;17m" + b" " * (20 * 12))
    for appearance in (REFERENCE_APPEARANCE, FLOWING_APPEARANCE):
        glyph_cache: dict = {}
        expected_bg = appearance.surface if appearance.flowing else (18, 23, 31)
        div = DividerDraw(5, 0, ObjectBounds(10, 0, 1, 12), ChromeOrientation.VERTICAL, False)
        p1 = RetainedDrawPlane(
            True, True, (RetainedRegionDraw(1, 1, 1, 0, 0, 20, 12, 0, 0, 0, 0, -4, False, (div,), ground=True),)
        )
        r1 = compose_terminal_frame_changes(
            pygame, terminal, font, 8, 12, retained_plane=p1, show_cursor=False,
            previous=None, appearance=appearance, glyph_cache=glyph_cache,
        )
        assert r1.surface.get_at((12, 12))[:3] == expected_bg
        # Removing the divider inside the GROUND region repaints cleanly back to appearance surface.
        inc = compose_terminal_frame_changes(
            pygame, terminal, font, 8, 12, retained_plane=plane_ground,
            show_cursor=False, previous=r1, appearance=appearance, glyph_cache=glyph_cache,
        )
        full = compose_terminal_frame_result(
            pygame, terminal, font, 8, 12, retained_plane=plane_ground,
            show_cursor=False, appearance=appearance,
        )
        assert pygame.image.tobytes(inc.surface, "RGBA") == pygame.image.tobytes(full.surface, "RGBA")
        assert inc.surface.get_at((10 * 8 + 4, 24))[:3] == expected_bg
