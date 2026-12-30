# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Seconds-scale off-screen coverage for semantic Pygame controls."""

from __future__ import annotations

from dataclasses import FrozenInstanceError, replace

import pytest

from rich_terminal import text_rules
from rich_terminal.apt1 import UINT32_MAX
from rich_terminal.pygame_view import (
    REFERENCE_TEXT_THEME,
    ControlIdentity,
    ControlSurface,
    PixelRect,
    RegionOcclusion,
    ResidualPoint,
    TextHitTarget,
    TextPosition,
    _menu_metrics,
    composite_draw_plane,
    composite_draw_plane_result,
    resolve_pointer,
)
from rich_terminal.retained_scene import (
    ControlKind,
    ControlState,
    ObjectBounds,
    RGBA,
)
from rich_terminal.retained_view import (
    GlyphRunDraw,
    MenuBarDraw,
    MenuDraw,
    MenuItemDraw,
    MenuSeparatorDraw,
    RetainedDrawPlane,
    RetainedRegionDraw,
    TabDraw,
    TabSetDraw,
    TextAreaDraw,
    TextGridDraw,
)
from rich_terminal.semantic_content import (
    SemanticContentFlag,
    SemanticTextContent,
    SemanticTextItem,
    SemanticTextRole,
    SemanticTextState,
    StyleRun,
    TextStyle,
)


VISIBLE = ControlState.VISIBLE
ENABLED = ControlState.ENABLED


class _ControlFont:
    """A deterministic sans-like rectangle font for layout and pixel oracles."""

    def __init__(self, pygame_module, *, character_width=6, height=12):
        self.pygame = pygame_module
        self.character_width = character_width
        self.height = height

    def get_linesize(self):
        return self.height

    def size(self, text):
        return len(text) * self.character_width, self.height

    def render(self, text, antialias, color):
        assert antialias
        glyph = self.pygame.Surface(
            (max(1, len(text) * self.character_width), self.height),
            flags=self.pygame.SRCALPHA,
        )
        glyph.fill((*color, 255))
        return glyph


class _GlyphFont:
    """Deterministic terminal monospace font with scalar-only glyph surfaces."""

    def __init__(self, pygame_module):
        self.pygame = pygame_module

    def size(self, text):
        return len(text), 1

    def render(self, text, antialias, color):
        assert antialias and len(text) == 1
        glyph = self.pygame.Surface((1, 1), flags=self.pygame.SRCALPHA)
        glyph.fill((*color, 255))
        return glyph


def _region(
    *draws,
    cols=30,
    rows=20,
    clipped=True,
    clip=None,
    region_id=1,
    z_order=0,
):
    if clip is None:
        clip = (0, 0, cols, rows) if clipped else (0, 0, 0, 0)
    return RetainedRegionDraw(
        11,
        7,
        region_id,
        0,
        0,
        cols,
        rows,
        *clip,
        z_order,
        clipped,
        draws,
    )


def _plane(*regions):
    return RetainedDrawPlane(True, True, regions)


def _item(control_id, order, label, shortcut="", *, state=VISIBLE | ENABLED):
    return MenuItemDraw(control_id, state, order, label, shortcut)


def _menu_bar(*, z_order=0, root_id=1, menu_id=2, bounds=None):
    if bounds is None:
        bounds = ObjectBounds(0, 0, 30, 4)
    file_menu = MenuDraw(
        menu_id,
        VISIBLE | ENABLED | ControlState.OPEN | ControlState.SELECTED,
        0,
        "File",
        (
            _item(
                menu_id + 1,
                0,
                "New document",
                "Ctrl+N",
                state=(
                    VISIBLE
                    | ENABLED
                    | ControlState.SELECTED
                    | ControlState.CHECKED
                ),
            ),
            _item(menu_id + 2, 1, "Unavailable", state=VISIBLE),
            MenuSeparatorDraw(menu_id + 3, VISIBLE, 2),
            _item(menu_id + 4, 3, "Close", "Ctrl+W"),
        ),
    )
    return MenuBarDraw(
        root_id,
        VISIBLE | ENABLED,
        0,
        z_order,
        bounds,
        (
            file_menu,
            MenuDraw(menu_id + 5, VISIBLE | ENABLED, 1, "Edit", ()),
            MenuDraw(menu_id + 6, VISIBLE, 2, "Help", ()),
        ),
    )


def _render(pygame, plane, *, hovered=None, pressed=None, size=(300, 200)):
    surface = pygame.Surface(size)
    surface.fill((184, 190, 201))
    result = composite_draw_plane_result(
        pygame,
        surface,
        plane,
        _GlyphFont(pygame),
        10,
        10,
        control_font=_ControlFont(pygame),
        hovered=hovered,
        pressed=pressed,
    )
    return surface, result


def _target(result, control_id):
    return next(
        target
        for target in result.hit_targets
        if target.identity.control_id == control_id
    )


def _popup_underlay_grid():
    return TextGridDraw(
        40,
        VISIBLE | ENABLED,
        0,
        1,
        ObjectBounds(0, 4, 30, 16),
        SemanticTextContent(
            content_revision=1,
            rows=1,
            columns=1,
            viewport_row=0,
            viewport_column=0,
            viewport_rows=1,
            viewport_columns=1,
            flags=SemanticContentFlag.READ_ONLY,
            primary_key=0,
            primary_offset=0,
            anchor_key=0,
            anchor_offset=0,
            items=(
                SemanticTextItem(
                    1, 0, 0, 1, 1,
                    SemanticTextRole.CONTENT,
                    SemanticTextState(0),
                    "Calendar",
                ),
            ),
        ),
    )


def test_open_menu_uses_modern_layered_pixels_and_enabled_hit_targets_only():
    pygame = pytest.importorskip("pygame")
    bar = _menu_bar()
    plane = _plane(_region(bar))
    edit_identity = ControlIdentity(11, 7, 7)

    idle_surface, idle = _render(pygame, plane)
    hover_surface, hovered = _render(pygame, plane, hovered=edit_identity)
    press_surface, pressed = _render(pygame, plane, pressed=edit_identity)

    # Root bars, disabled menus/items, and separators are deliberately absent.
    assert [target.identity.control_id for target in idle.hit_targets] == [
        2,
        7,
        3,
        6,
    ]
    assert [target.kind for target in idle.hit_targets] == [
        ControlKind.MENU,
        ControlKind.MENU,
        ControlKind.MENU_ITEM,
        ControlKind.MENU_ITEM,
    ]
    assert idle.hit_targets == hovered.hit_targets == pressed.hit_targets
    assert isinstance(idle.hit_targets, tuple)
    assert all(isinstance(target.rect, PixelRect) for target in idle.hit_targets)
    assert all(not isinstance(target.rect, pygame.Rect) for target in idle.hit_targets)
    with pytest.raises(FrozenInstanceError):
        idle.hit_targets[0].rect.left = 99

    # The open bar and popup form dark layers over the caller's CELL surface.
    assert tuple(idle_surface.get_at((150, 20)))[:3] != (184, 190, 201)
    assert tuple(idle_surface.get_at((10, 50)))[:3] != (184, 190, 201)

    # Transient state is renderer-local and visibly differentiates each phase.
    edit = _target(idle, 7).rect
    state_pixel = (edit.left + 2, (edit.top + edit.bottom) // 2)
    assert len(
        {
            tuple(idle_surface.get_at(state_pixel))[:3],
            tuple(hover_surface.get_at(state_pixel))[:3],
            tuple(press_surface.get_at(state_pixel))[:3],
        }
    ) == 3

    # A checked selected row contains an opaque, code-drawn blue checkmark.
    selected = _target(idle, 3).rect
    check_pixels = {
        tuple(idle_surface.get_at((x, y)))[:3]
        for x in range(selected.left, min(selected.right, selected.left + 22))
        for y in range(selected.top, selected.bottom)
    }
    assert (78, 139, 246) in check_pixels


def test_popup_leaves_a_visible_gap_between_the_widest_label_and_its_shortcut():
    pygame = pytest.importorskip("pygame")
    font = _ControlFont(pygame)
    metrics = _menu_metrics(font, 10, 10)
    bar = _menu_bar()
    entry = bar.menus[0].entries[0]
    surface, result = _render(pygame, _plane(_region(bar)))
    row = _target(result, entry.control_id).rect
    y = (row.top + row.bottom) // 2
    start = row.left + metrics.popup_padding + metrics.check_column + metrics.gap
    label_end = start + font.size(entry.label)[0]
    shortcut_start = row.right - metrics.popup_padding - font.size(entry.shortcut)[0]

    # The rectangle font fills the exact label and shortcut advances.
    # Both sit inside the clickable row, which is inset from the popup.
    assert shortcut_start - label_end >= metrics.shortcut_gap
    background = surface.get_at((label_end, y))
    assert surface.get_at((label_end - 1, y)) != background
    assert surface.get_at((shortcut_start, y)) != background
    assert all(surface.get_at((x, y)) == background for x in range(label_end, shortcut_start))


def test_hit_geometry_is_deterministic_and_reverse_painter_order_wins():
    pygame = pytest.importorskip("pygame")
    lower = _menu_bar(z_order=0, root_id=1, menu_id=2)
    upper = _menu_bar(z_order=1, root_id=20, menu_id=21)
    plane = _plane(_region(lower, upper))

    _, first = _render(pygame, plane)
    _, second = _render(pygame, plane)

    assert first.hit_targets == second.hit_targets
    lower_file = _target(first, 2)
    point = (
        (lower_file.rect.left + lower_file.rect.right) // 2,
        (lower_file.rect.top + lower_file.rect.bottom) // 2,
    )
    assert first.hit_test(*point).identity.control_id == 21

    # Deferred popups preserve the same root order as the ordinary bars.
    lower_item = _target(first, 3).rect
    popup_point = (lower_item.left + 2, lower_item.top + 2)
    assert first.hit_test(*popup_point).identity.control_id == 22


def test_menu_popup_paints_above_later_text_grid_without_changing_geometry():
    pygame = pytest.importorskip("pygame")
    bar = _menu_bar()
    grid = _popup_underlay_grid()
    menu_surface, menu_result = _render(pygame, _plane(_region(bar)))
    grid_surface, _ = _render(pygame, _plane(_region(grid)))

    surface, result = _render(pygame, _plane(_region(bar, grid)))

    assert result.hit_targets == menu_result.hit_targets
    for target in result.hit_targets:
        if target.kind != ControlKind.MENU_ITEM:
            continue
        rect = target.rect
        area = pygame.Rect(rect.left, rect.top, rect.width, rect.height)
        assert pygame.image.tostring(surface.subsurface(area), "RGB") == (
            pygame.image.tostring(menu_surface.subsurface(area), "RGB")
        )
        assert result.hit_test(rect.left + 2, rect.top + 2) == target
    # The collection still paints its ordinary area outside the popup.
    assert surface.get_at((290, 190)) == grid_surface.get_at((290, 190))
    assert surface.get_at((290, 190)) != menu_surface.get_at((290, 190))


def test_menu_popup_hit_targets_follow_later_tabset_targets():
    pygame = pytest.importorskip("pygame")
    bar = _menu_bar()
    tabs = TabSetDraw(
        50,
        VISIBLE | ENABLED,
        0,
        1,
        ObjectBounds(0, 4, 30, 4),
        (TabDraw(51, VISIBLE | ENABLED, 0, "Behind", ""),),
    )

    _, result = _render(pygame, _plane(_region(bar, tabs)))

    item = _target(result, 3)
    tab = _target(result, 51)
    point = (
        max(item.rect.left, tab.rect.left) + 2,
        max(item.rect.top, tab.rect.top) + 2,
    )
    assert item.rect.contains(*point) and tab.rect.contains(*point)
    assert result.hit_entries.index(tab) < result.hit_entries.index(item)
    assert result.hit_test(*point) == item


def test_popup_disabled_row_separator_and_padding_block_underlying_tab():
    pygame = pytest.importorskip("pygame")
    bar = _menu_bar()
    tabs = TabSetDraw(
        50,
        VISIBLE | ENABLED,
        0,
        1,
        ObjectBounds(0, 4, 30, 8),
        (TabDraw(51, VISIBLE | ENABLED, 0, "Behind", ""),),
    )
    menu_surface, menu_result = _render(pygame, _plane(_region(bar)))

    surface, result = _render(pygame, _plane(_region(bar, tabs)))

    item = _target(result, 3).rect
    tab = _target(result, 51).rect
    points = {
        "disabled row": (item.left + 2, item.bottom + 2),
        "separator": (item.left + 2, item.bottom + item.height + 2),
        "padding": (min(item.right, tab.right) - 2, item.top - 2),
    }
    for description, point in points.items():
        assert tab.contains(*point), description
        assert menu_result.hit_test(*point) is None, description
        assert result.hit_test(*point) is None, description
        assert surface.get_at(point) == menu_surface.get_at(point), description


def test_higher_clipped_region_paints_and_occludes_above_deferred_popup():
    pygame = pytest.importorskip("pygame")
    lower = _region(_menu_bar(), _popup_underlay_grid(), region_id=1)
    upper_color = (190, 30, 80)
    upper = _region(
        GlyphRunDraw(
            90,
            0,
            ObjectBounds(0, 0, 30, 20),
            RGBA(0, 0, 0, 0),
            RGBA(*upper_color, 255),
            0,
            "",
        ),
        region_id=2,
        z_order=1,
        clip=(0, 4, 10, 10),
    )
    lower_surface, lower_result = _render(pygame, _plane(lower))

    surface, result = _render(pygame, _plane(lower, upper))

    item = _target(result, 3)
    y = (item.rect.top + item.rect.bottom) // 2
    covered = (item.rect.left + 2, y)
    exposed = (item.rect.right - 2, y)
    assert covered[0] < 100 < exposed[0]
    assert tuple(surface.get_at(covered))[:3] == upper_color
    assert result.hit_test(*covered) is None
    assert surface.get_at(exposed) == lower_surface.get_at(exposed)
    assert result.hit_test(*exposed) == _target(lower_result, 3)
    barrier = result.hit_entries[-1]
    assert isinstance(barrier, RegionOcclusion) and barrier.region_id == 2


@pytest.mark.parametrize(
    "upper_draws",
    (
        (),
        (
            GlyphRunDraw(
                90,
                0,
                ObjectBounds(0, 0, 1, 1),
                RGBA(230, 240, 250, 255),
                RGBA(10, 20, 30, 255),
                0,
                "X",
            ),
        ),
    ),
    ids=("empty", "non-control"),
)
def test_higher_region_coverage_blocks_lower_control_click_through(upper_draws):
    pygame = pytest.importorskip("pygame")
    lower = _region(_menu_bar(), region_id=1, z_order=0)
    upper = _region(*upper_draws, region_id=2, z_order=1)

    _, result = _render(pygame, _plane(lower, upper))

    lower_file = _target(result, 2)
    point = (
        (lower_file.rect.left + lower_file.rect.right) // 2,
        (lower_file.rect.top + lower_file.rect.bottom) // 2,
    )
    assert isinstance(result.hit_entries[-1], RegionOcclusion)
    assert result.hit_entries[-1].region_id == 2
    assert result.hit_test(*point) is None


def test_clipped_higher_region_barrier_blocks_only_inside_its_physical_clip():
    pygame = pytest.importorskip("pygame")
    lower = _region(_menu_bar(), region_id=1, z_order=0)
    upper = _region(
        region_id=2,
        z_order=1,
        clip=(0, 0, 1, 4),
    )

    _, result = _render(pygame, _plane(lower, upper))

    lower_file = _target(result, 2)
    barrier = next(
        entry
        for entry in result.hit_entries
        if isinstance(entry, RegionOcclusion) and entry.region_id == 2
    )
    y = (lower_file.rect.top + lower_file.rect.bottom) // 2
    assert lower_file.rect.left < barrier.rect.right < lower_file.rect.right
    assert barrier.rect.top <= y < barrier.rect.bottom
    assert result.hit_test(barrier.rect.right - 1, y) is None
    assert result.hit_test(barrier.rect.right, y).identity.control_id == 2


def test_higher_region_control_wins_before_its_own_occlusion_barrier():
    pygame = pytest.importorskip("pygame")
    lower = _region(
        _menu_bar(root_id=1, menu_id=2),
        region_id=1,
        z_order=0,
    )
    upper = _region(
        _menu_bar(root_id=20, menu_id=21),
        region_id=2,
        z_order=1,
    )

    _, result = _render(pygame, _plane(lower, upper))

    lower_file = _target(result, 2)
    point = (
        (lower_file.rect.left + lower_file.rect.right) // 2,
        (lower_file.rect.top + lower_file.rect.bottom) // 2,
    )
    upper_barrier_index = next(
        index
        for index, entry in enumerate(result.hit_entries)
        if isinstance(entry, RegionOcclusion) and entry.region_id == 2
    )
    upper_target_index = result.hit_entries.index(_target(result, 21))
    assert upper_barrier_index < upper_target_index
    assert result.hit_test(*point).identity.control_id == 21


def test_popup_flips_above_and_clips_to_the_renderer_viewport():
    pygame = pytest.importorskip("pygame")
    bounds = ObjectBounds(
        0,
        6,
        12,
        3,
    )
    long_menu = MenuDraw(
        2,
        VISIBLE | ENABLED | ControlState.OPEN,
        0,
        "File",
        (
            _item(3, 0, "A very long renderer-owned menu label", "Ctrl+Shift+N"),
            _item(4, 1, "Second row"),
            _item(5, 2, "Third row"),
        ),
    )
    bar = MenuBarDraw(
        1,
        VISIBLE | ENABLED,
        0,
        0,
        bounds,
        (long_menu,),
    )
    plane = _plane(_region(bar, cols=12, rows=9, clipped=True))

    _, result = _render(pygame, plane, size=(120, 90))

    menu = _target(result, 2).rect
    items = [_target(result, control_id).rect for control_id in (3, 4, 5)]
    assert max(item.bottom for item in items) < menu.top
    assert any(item.right == 120 for item in items)
    assert all(
        0 <= edge <= limit
        for item in items
        for edge, limit in (
            (item.left, 120),
            (item.right, 120),
            (item.top, 90),
            (item.bottom, 90),
        )
    )


def test_legacy_glyph_composition_keeps_surface_return_and_empty_hit_map():
    pygame = pytest.importorskip("pygame")
    glyph = GlyphRunDraw(
        1,
        0,
        ObjectBounds(0, 0, 2, 1),
        RGBA(230, 240, 250, 255),
        RGBA(10, 20, 30, 255),
        0,
        "AB",
    )
    plane = _plane(_region(glyph, cols=2, rows=1))
    font = _GlyphFont(pygame)
    legacy_surface = pygame.Surface((20, 10))
    result_surface = composite_draw_plane(
        pygame,
        legacy_surface,
        plane,
        font,
        10,
        10,
    )
    result_surface_2 = pygame.Surface((20, 10))
    result = composite_draw_plane_result(
        pygame,
        result_surface_2,
        plane,
        font,
        10,
        10,
    )

    assert result_surface is legacy_surface
    assert result.surface is result_surface_2
    assert result.hit_targets == ()
    assert tuple(result_surface_2.get_at((5, 5)))[:3] == (10, 20, 30)


def test_text_area_paints_exact_viewport_selection_and_persistent_caret():
    pygame = pytest.importorskip("pygame")
    content = SemanticTextContent(
        content_revision=1,
        rows=3,
        columns=5,
        viewport_row=1,
        viewport_column=1,
        viewport_rows=2,
        viewport_columns=4,
        flags=SemanticContentFlag(0),
        primary_key=2,
        primary_offset=4,
        anchor_key=2,
        anchor_offset=2,
        items=(
            SemanticTextItem(
                1,
                0,
                0,
                1,
                5,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "OFF",
            ),
            SemanticTextItem(
                2,
                1,
                0,
                1,
                5,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "ABCDE",
            ),
        ),
    )
    area = TextAreaDraw(
        30,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 6, 4),
        content,
    )
    plane = _plane(_region(area, cols=8, rows=4))

    surface, result = _render(pygame, plane, size=(80, 40))

    assert result.hit_targets == ()
    # The semantic root is an opaque semantic representation over the CELL
    # fallback; pixels outside that root retain the caller-owned CELL raster.
    assert tuple(surface.get_at((70, 20)))[:3] == (184, 190, 201)
    assert tuple(surface.get_at((10, 30)))[:3] != (184, 190, 201)
    # Offsets 2..4 select two exact scalar slots in the first visible row.
    assert tuple(surface.get_at((20, 3)))[:3] != tuple(
        surface.get_at((5, 3))
    )[:3]
    # The primary position is rendered persistently at viewport-relative edge 3.
    assert tuple(surface.get_at((45, 5)))[:3] == (78, 139, 246)


def test_text_area_clip_does_not_reflow_or_relocate_an_offscreen_endpoint():
    pygame = pytest.importorskip("pygame")

    class RecordingGlyphFont(_GlyphFont):
        def __init__(self, pygame_module):
            super().__init__(pygame_module)
            self.rendered = []

        def render(self, text, antialias, color):
            self.rendered.append(text)
            return super().render(text, antialias, color)

    content = SemanticTextContent(
        content_revision=2,
        rows=2,
        columns=4,
        viewport_row=1,
        viewport_column=0,
        viewport_rows=1,
        viewport_columns=4,
        flags=SemanticContentFlag(0),
        primary_key=2,
        primary_offset=2,
        anchor_key=1,
        anchor_offset=1,
        items=(
            SemanticTextItem(
                1,
                0,
                0,
                1,
                4,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "ZZZZ",
            ),
            SemanticTextItem(
                2,
                1,
                0,
                1,
                4,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "ABCD",
            ),
        ),
    )
    area = TextAreaDraw(
        31,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 4, 1),
        content,
    )
    surface = pygame.Surface((40, 10))
    surface.fill((184, 190, 201))
    surface.set_clip(pygame.Rect(10, 0, 20, 10))
    font = RecordingGlyphFont(pygame)

    result = composite_draw_plane_result(
        pygame,
        surface,
        _plane(_region(area, cols=4, rows=1)),
        font,
        10,
        10,
    )

    assert result.hit_targets == ()
    assert font.rendered == ["B", "C"]
    assert tuple(surface.get_at((5, 5)))[:3] == (184, 190, 201)
    assert tuple(surface.get_at((20, 5)))[:3] == (78, 139, 246)


def test_text_grid_maps_spans_and_states_without_inventing_item_hits():
    pygame = pytest.importorskip("pygame")
    content = SemanticTextContent(
        content_revision=4,
        rows=4,
        columns=4,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=4,
        viewport_columns=4,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=4,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1,
                0,
                0,
                1,
                4,
                SemanticTextRole.COLUMN_HEADER,
                SemanticTextState(0),
                "Week",
            ),
            SemanticTextItem(
                2,
                1,
                0,
                1,
                2,
                SemanticTextRole.CONTENT,
                SemanticTextState.CURRENT,
                "Today",
            ),
            SemanticTextItem(
                3,
                1,
                2,
                1,
                2,
                SemanticTextRole.CONTENT,
                SemanticTextState.UNAVAILABLE,
                "Busy",
            ),
            SemanticTextItem(
                4,
                2,
                1,
                1,
                2,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "Selected",
            ),
        ),
    )
    grid = TextGridDraw(
        40,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 12, 8),
        content,
    )

    surface, result = _render(
        pygame,
        _plane(_region(grid, cols=12, rows=8)),
        size=(120, 80),
    )

    assert result.hit_targets == ()
    header = tuple(surface.get_at((5, 3)))[:3]
    unavailable = tuple(surface.get_at((65, 23)))[:3]
    primary = tuple(surface.get_at((35, 43)))[:3]
    blank = tuple(surface.get_at((5, 65)))[:3]
    assert len({header, unavailable, primary, blank}) == 4
    assert tuple(surface.get_at((1, 21)))[:3] == (78, 139, 246)


def test_tabset_owns_layout_and_emits_only_enabled_tab_targets():
    pygame = pytest.importorskip("pygame")
    tabset = TabSetDraw(
        50,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 12, 4),
        (
            TabDraw(51, VISIBLE | ENABLED | ControlState.SELECTED, 0, "Pad", ""),
            TabDraw(52, VISIBLE | ENABLED, 1, "Daybook", "D"),
            TabDraw(53, VISIBLE, 2, "Disabled", ""),
        ),
    )
    # The labels do not fit this root naturally, so the renderer's generic
    # overflow policy gives every semantic tab one deterministic partition.
    plane = _plane(_region(tabset, cols=12, rows=4))
    hover_identity = ControlIdentity(11, 7, 52)

    idle_surface, idle = _render(pygame, plane, size=(120, 40))
    hover_surface, hovered = _render(
        pygame,
        plane,
        hovered=hover_identity,
        size=(120, 40),
    )

    assert [target.identity.control_id for target in idle.hit_targets] == [51, 52]
    assert [target.kind for target in idle.hit_targets] == [
        ControlKind.TAB,
        ControlKind.TAB,
    ]
    assert idle.hit_targets == hovered.hit_targets
    daybook = _target(idle, 52).rect
    point = (daybook.left + 2, (daybook.top + daybook.bottom) // 2)
    assert idle.hit_test(*point).identity == hover_identity
    assert tuple(idle_surface.get_at(point))[:3] != tuple(
        hover_surface.get_at(point)
    )[:3]


def test_later_tabset_wins_hit_testing_in_painter_order():
    pygame = pytest.importorskip("pygame")
    bounds = ObjectBounds(0, 0, 12, 4)
    lower = TabSetDraw(
        70,
        VISIBLE | ENABLED,
        0,
        0,
        bounds,
        (TabDraw(71, VISIBLE | ENABLED, 0, "Lower", ""),),
    )
    upper = TabSetDraw(
        80,
        VISIBLE | ENABLED,
        0,
        1,
        bounds,
        (TabDraw(81, VISIBLE | ENABLED, 0, "Upper", ""),),
    )

    _, result = _render(
        pygame,
        _plane(_region(lower, upper, cols=12, rows=4)),
        size=(120, 40),
    )

    lower_target = _target(result, 71)
    point = (
        (lower_target.rect.left + lower_target.rect.right) // 2,
        (lower_target.rect.top + lower_target.rect.bottom) // 2,
    )
    assert result.hit_test(*point).identity.control_id == 81


def test_grid_rasterizes_only_visible_scalars_without_a_logical_cell_matrix():
    pygame = pytest.importorskip("pygame")

    class CountingFont(_ControlFont):
        def __init__(self, pygame_module):
            super().__init__(pygame_module)
            self.render_calls = []

        def render(self, text, antialias, color):
            self.render_calls.append(text)
            return super().render(text, antialias, color)

    text = "X" * 10_000
    content = SemanticTextContent(
        content_revision=1,
        rows=1,
        columns=10_000,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=1,
        viewport_columns=10_000,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=0,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1,
                0,
                0,
                1,
                10_000,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                text,
            ),
        ),
    )
    grid = TextGridDraw(
        60,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 4, 1),
        content,
    )
    font = CountingFont(pygame)
    surface = pygame.Surface((40, 10))

    result = composite_draw_plane_result(
        pygame,
        surface,
        _plane(_region(grid, cols=4, rows=1)),
        _GlyphFont(pygame),
        10,
        10,
        control_font=font,
    )

    assert result.hit_targets == ()
    assert 0 < len(font.render_calls) < 10
    assert all(len(call) == 1 for call in font.render_calls)


def test_grid_clips_extreme_u32_spans_before_constructing_pygame_rects():
    pygame = pytest.importorskip("pygame")
    content = SemanticTextContent(
        content_revision=6,
        rows=UINT32_MAX,
        columns=UINT32_MAX,
        viewport_row=UINT32_MAX - 1,
        viewport_column=UINT32_MAX - 1,
        viewport_rows=1,
        viewport_columns=1,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=0,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1,
                0,
                0,
                UINT32_MAX,
                UINT32_MAX,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                "X",
            ),
        ),
    )
    grid = TextGridDraw(
        61,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 4, 1),
        content,
    )
    surface = pygame.Surface((40, 10))
    surface.fill((184, 190, 201))
    # Neither the root edge nor any true item edge crosses this interior clip.
    # Its left edge must therefore remain ordinary item fill, not a border
    # invented by saturating the item's extreme logical origin to the clip.
    surface.set_clip(pygame.Rect(10, 1, 20, 8))

    result = composite_draw_plane_result(
        pygame,
        surface,
        _plane(_region(grid, cols=4, rows=1)),
        _GlyphFont(pygame),
        10,
        10,
        control_font=_ControlFont(pygame),
    )

    assert result.hit_targets == ()
    assert tuple(surface.get_at((10, 5)))[:3] == tuple(
        surface.get_at((20, 5))
    )[:3]
    assert tuple(surface.get_at((10, 5)))[:3] != (184, 190, 201)


def _area_content(*, revision=1):
    return SemanticTextContent(
        content_revision=revision,
        rows=3,
        columns=5,
        viewport_row=1,
        viewport_column=1,
        viewport_rows=2,
        viewport_columns=4,
        flags=SemanticContentFlag(0),
        primary_key=2,
        primary_offset=4,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1, 0, 0, 1, 5,
                SemanticTextRole.CONTENT, SemanticTextState(0), "OFF",
            ),
            SemanticTextItem(
                2, 1, 0, 1, 5,
                SemanticTextRole.CONTENT, SemanticTextState(0), "ABCDE",
            ),
        ),
    )


def _resolve(result, x, y):
    return resolve_pointer(result.hit_entries, x, y, cell_width=10, cell_height=10)


def test_text_area_target_maps_points_with_the_painted_partition():
    pygame = pytest.importorskip("pygame")
    area = TextAreaDraw(
        30, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 6, 4), _area_content(revision=9)
    )
    _, result = _render(pygame, _plane(_region(area, cols=8, rows=4)), size=(80, 40))

    targets = [entry for entry in result.hit_entries if isinstance(entry, TextHitTarget)]
    assert len(targets) == 1
    target = targets[0]
    assert target.identity == ControlIdentity(11, 7, 30)
    assert target.kind is ControlKind.TEXT_AREA
    assert target.content_revision == 9
    assert target.rect == PixelRect(0, 0, 60, 40)
    # Text roots are not activation targets and stay out of that view.
    assert result.hit_targets == ()

    # Two logical rows over 40 pixels and four scalar columns over 60 pixels,
    # starting at logical row 1 and column 1, exactly as painted.
    assert target.position_at(5, 5) == TextPosition(2, 1)
    assert target.position_at(50, 5) == TextPosition(2, 4)
    # Past the document end the caret goes to the end of the last row.
    assert target.position_at(5, 25) == TextPosition(2, 5)
    assert target.position_at(70, 5) is None
    assert target.position_at(70, 5, clamp=True) == TextPosition(2, 4)
    assert target.position_at(-4, -9, clamp=True) == TextPosition(2, 1)

    assert _resolve(result, 5, 5) is target
    # Region pixels beside the root show CELL content: a raw cell.
    assert _resolve(result, 70, 5) == ResidualPoint(7, 0)
    assert _resolve(result, 75, 35) == ResidualPoint(7, 3)


def test_disabled_text_root_blocks_raw_input_without_a_text_target():
    pygame = pytest.importorskip("pygame")
    area = TextAreaDraw(
        30, VISIBLE, 0, 0, ObjectBounds(0, 0, 6, 4), _area_content()
    )
    _, result = _render(pygame, _plane(_region(area, cols=8, rows=4)), size=(80, 40))

    surfaces = [entry for entry in result.hit_entries if isinstance(entry, ControlSurface)]
    assert [surface.control_id for surface in surfaces] == [30]
    assert not any(isinstance(entry, TextHitTarget) for entry in result.hit_entries)
    assert _resolve(result, 5, 5) is None
    assert _resolve(result, 70, 5) == ResidualPoint(7, 0)


def test_text_grid_target_names_only_selectable_content_items():
    pygame = pytest.importorskip("pygame")
    content = SemanticTextContent(
        content_revision=4,
        rows=4,
        columns=4,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=4,
        viewport_columns=4,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=4,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1, 0, 0, 1, 4,
                SemanticTextRole.COLUMN_HEADER, SemanticTextState(0), "Week",
            ),
            SemanticTextItem(
                3, 1, 2, 1, 2,
                SemanticTextRole.CONTENT, SemanticTextState.UNAVAILABLE, "Busy",
            ),
            SemanticTextItem(
                4, 2, 1, 1, 2,
                SemanticTextRole.CONTENT, SemanticTextState(0), "Selected",
            ),
        ),
    )
    grid = TextGridDraw(40, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 12, 8), content)
    _, result = _render(pygame, _plane(_region(grid, cols=12, rows=8)), size=(120, 80))

    target = _resolve(result, 35, 43)
    assert isinstance(target, TextHitTarget)
    assert target.kind is ControlKind.TEXT_GRID
    assert target.position_at(35, 43) == TextPosition(4, 0)
    assert target.position_at(65, 43) == TextPosition(4, 0)
    assert target.position_at(65, 23) is None  # unavailable
    assert target.position_at(5, 3) is None  # header
    assert target.position_at(5, 65) is None  # no item


def test_renderer_laid_out_controls_are_surfaces_that_swallow_raw_points():
    pygame = pytest.importorskip("pygame")
    tabset = TabSetDraw(
        50,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 6, 30, 2),
        (TabDraw(51, VISIBLE | ENABLED | ControlState.SELECTED, 0, "Pad", ""),),
    )
    plane = _plane(_region(_menu_bar(bounds=ObjectBounds(0, 0, 30, 2)), tabset))
    _, result = _render(pygame, plane)

    surface_ids = [
        entry.control_id
        for entry in result.hit_entries
        if isinstance(entry, ControlSurface)
    ]
    # The menu bar, its open File popup, and the tabset are all surfaces.
    assert 1 in surface_ids and 2 in surface_ids and 50 in surface_ids
    # A surface precedes its own targets, so targets still win.
    bar_surface = next(
        entry for entry in result.hit_entries
        if isinstance(entry, ControlSurface) and entry.control_id == 1
    )
    file_title = _target(result, 2)
    assert result.hit_entries.index(bar_surface) < result.hit_entries.index(file_title)
    title_point = (file_title.rect.left + 1, file_title.rect.top + 1)
    assert _resolve(result, *title_point) == file_title

    # Empty menu bar and tab strip pixels are laid out by the renderer, so they
    # never become raw cells; plain region pixels do.
    assert _resolve(result, 295, 5) is None
    tab = _target(result, 51)
    assert _resolve(result, tab.rect.right + 5, tab.rect.top + 1) is None
    assert _resolve(result, 295, 195) == ResidualPoint(29, 19)


class _ClusterFont:
    """Monospace test font: each character's display text renders as one
    3x1 glyph in a colour of its own, so a pixel names the glyph drawn
    there.  Its second pixel is clear of the root's one-pixel border."""

    def __init__(self, pygame_module):
        self.pygame = pygame_module
        self.colors: dict[str, tuple[int, int, int]] = {}

    def size(self, text):
        return len(text), 1

    def render(self, text, antialias, color):
        assert antialias
        rgb = self.colors.setdefault(text, (len(self.colors) + 1, 7, 9))
        glyph = self.pygame.Surface((3, 1), flags=self.pygame.SRCALPHA)
        glyph.fill((*rgb, 255))
        return glyph

    def glyph_at(self, surface, x, y):
        rgb = tuple(surface.get_at((x, y)))[:3]
        return next((text for text, color in self.colors.items() if color == rgb), None)


def _mixed_area(
    *items, flags=SemanticContentFlag(0), primary=(0, 0), anchor=(0, 0), columns=6
):
    """A text area six columns wide whose rows are ITEMS, one per row."""

    content = SemanticTextContent(
        content_revision=1,
        rows=len(items),
        columns=columns,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=len(items),
        viewport_columns=6,
        flags=flags,
        primary_key=primary[0],
        primary_offset=primary[1],
        anchor_key=anchor[0],
        anchor_offset=anchor[1],
        items=tuple(
            SemanticTextItem(
                row + 1, row, 0, 1, columns,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                text,
            )
            for row, text in enumerate(items)
        ),
    )
    return TextAreaDraw(32, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 6, len(items)), content)


def _paint_area(pygame, area, rows):
    # Six columns and ROWS rows of ten-pixel cells.
    surface = pygame.Surface((60, 10 * rows))
    surface.fill((184, 190, 201))
    font = _ClusterFont(pygame)
    composite_draw_plane_result(
        pygame, surface, _plane(_region(area, cols=6, rows=rows)), font, 10, 10
    )
    return surface, font


def _row_glyphs(surface, font, row):
    return [font.glyph_at(surface, 10 * slot + 1, 10 * row + 5) for slot in range(6)]


_WIDE_ROW = "a\u4e2db"  # four cells
_HEBREW_ROW = "\u05d0\u05d1\u05d2"  # RTL, three cells
_MIXED_ROW = "ab\u05d0\u05d1cd"  # LTR with an RTL run inside


def test_text_area_rows_take_their_cells_in_visual_order():
    pygame = pytest.importorskip("pygame")
    surface, font = _paint_area(
        pygame, _mixed_area(_WIDE_ROW, _HEBREW_ROW, _MIXED_ROW, "e\u0301x"), 4
    )
    # A wide character takes two slots, drawn once from the first.
    assert _row_glyphs(surface, font, 0) == ["a", "\u4e2d", None, "b", None, None]
    # An RTL row is mirrored and starts at the right edge.
    assert _row_glyphs(surface, font, 1) == [None, None, None, "\u05d2", "\u05d1", "\u05d0"]
    assert _row_glyphs(surface, font, 2) == ["a", "b", "\u05d1", "\u05d0", "c", "d"]
    # A character of several scalars is one glyph cluster.
    assert _row_glyphs(surface, font, 3) == ["e\u0301", "x", None, None, None, None]


def test_text_area_rows_follow_the_content_direction():
    pygame = pytest.importorskip("pygame")
    surface, font = _paint_area(
        pygame, _mixed_area("ab", flags=SemanticContentFlag.DIRECTION_RTL), 1
    )
    assert _row_glyphs(surface, font, 0) == [None, None, None, None, "a", "b"]


def test_text_area_does_not_draw_a_wide_character_the_viewport_cuts():
    pygame = pytest.importorskip("pygame")
    surface, font = _paint_area(pygame, _mixed_area("abcde\u4e2d", columns=7), 1)
    assert _row_glyphs(surface, font, 0) == ["a", "b", "c", "d", "e", None]


def test_text_area_selection_covers_exactly_the_selected_characters():
    pygame = pytest.importorskip("pygame")
    # Offsets 1..3 select "b" and the Hebrew letter after it, whose cells
    # are not next to each other.
    surface, font = _paint_area(
        pygame, _mixed_area(_MIXED_ROW, primary=(1, 3), anchor=(1, 1)), 1
    )
    selected = [
        tuple(surface.get_at((10 * slot + 5, 5)))[:3] == (42, 75, 122)
        for slot in range(6)
    ]
    assert selected == [False, True, False, True, False, False]


@pytest.mark.parametrize(
    ("text", "offset", "caret_x"),
    [
        # The left edge of an LTR character, and past an LTR row's end.
        (_WIDE_ROW, 1, 10),
        (_WIDE_ROW, 3, 40),
        # The right edge of an RTL character, and left of an RTL row's end.
        (_HEBREW_ROW, 1, 50),
        (_HEBREW_ROW, 3, 30),
    ],
)
def test_text_area_caret_stands_at_the_leading_edge(text, offset, caret_x):
    pygame = pytest.importorskip("pygame")
    surface, _font = _paint_area(pygame, _mixed_area(text, primary=(1, offset)), 1)
    caret = [
        x for x in range(60) if tuple(surface.get_at((x, 5)))[:3] == (78, 139, 246)
    ]
    assert caret == [caret_x]


def test_text_area_points_name_character_starts_and_row_ends():
    target = TextHitTarget(
        ControlIdentity(7, 2, 30),
        ControlKind.TEXT_AREA,
        PixelRect(0, 0, 60, 20),
        anchor_left=0,
        anchor_top=0,
        anchor_width=60,
        anchor_height=20,
        content_revision=1,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=2,
        viewport_columns=6,
        rows=((0, 1, _WIDE_ROW), (1, 2, _HEBREW_ROW)),
    )

    def offsets(y):
        return [target.position_at(10 * slot + 5, y).scalar_offset for slot in range(6)]

    # The wide character's second cell names its start; past the LTR row's
    # content names its end.
    assert offsets(5) == [0, 1, 1, 2, 3, 3]
    # Left of the RTL content is its end side; its cells name their
    # characters' starts from the right.
    assert offsets(15) == [3, 3, 3, 2, 1, 0]


def _visual(text):
    """The reference layout's display text per character, left to right."""

    return [placed.text for placed in text_rules.layout_row(text).characters]


_ARABIC = "\u0645\u0631\u062d\u0628\u0627"
_HEBREW_WORD = "\u05e9\u05dc\u05d5\u05dd"


def test_text_grid_items_are_laid_out_as_paragraphs():
    pygame = pytest.importorskip("pygame")

    class RecordingGlyphFont(_GlyphFont):
        def __init__(self, pygame_module):
            super().__init__(pygame_module)
            self.rendered = []

        def render(self, text, antialias, color):
            self.rendered.append(text)
            return super().render(text, antialias, color)

    content = SemanticTextContent(
        content_revision=1,
        rows=1,
        columns=1,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=1,
        viewport_columns=1,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=0,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1, 0, 0, 1, 1, SemanticTextRole.CONTENT, SemanticTextState(0), _ARABIC
            ),
        ),
    )
    grid = TextGridDraw(40, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 4), content)
    surface = pygame.Surface((300, 200))
    font = RecordingGlyphFont(pygame)
    composite_draw_plane_result(pygame, surface, _plane(_region(grid)), font, 10, 10)
    # Visual order, with each letter in its joined form.
    assert font.rendered == _visual(_ARABIC)
    assert font.rendered != list(_ARABIC)


def test_tab_labels_are_laid_out_as_paragraphs():
    pygame = pytest.importorskip("pygame")

    class RecordingControlFont(_ControlFont):
        def __init__(self, pygame_module):
            super().__init__(pygame_module)
            self.rendered = []

        def render(self, text, antialias, color):
            self.rendered.append(text)
            return super().render(text, antialias, color)

    tabs = TabSetDraw(
        50,
        VISIBLE | ENABLED,
        0,
        0,
        ObjectBounds(0, 0, 30, 4),
        (TabDraw(51, VISIBLE | ENABLED, 0, _HEBREW_WORD, ""),),
    )
    surface = pygame.Surface((300, 200))
    font = RecordingControlFont(pygame)
    composite_draw_plane_result(
        pygame,
        surface,
        _plane(_region(tabs)),
        _GlyphFont(pygame),
        10,
        10,
        control_font=font,
    )
    assert _visual(_HEBREW_WORD) == list(reversed(_HEBREW_WORD))
    assert font.rendered == _visual(_HEBREW_WORD)


class _StyleFont:
    """Monospace test font that remembers how each glyph was asked for:
    each distinct (text, colour, bold, italic) renders as a 3x1 glyph in an
    identifying colour of its own."""

    def __init__(self, pygame_module):
        self.pygame = pygame_module
        self.bold = False
        self.italic = False
        self.drawn: dict[tuple[int, int, int], tuple] = {}

    def size(self, text):
        return len(text), 1

    def get_bold(self):
        return self.bold

    def set_bold(self, value):
        self.bold = bool(value)

    def get_italic(self):
        return self.italic

    def set_italic(self, value):
        self.italic = bool(value)

    def render(self, text, antialias, color):
        look = (text, tuple(color)[:3], self.bold, self.italic)
        for rgb, known in self.drawn.items():
            if known == look:
                break
        else:
            rgb = (len(self.drawn) + 1, 11, 13)
            self.drawn[rgb] = look
        glyph = self.pygame.Surface((3, 1), flags=self.pygame.SRCALPHA)
        glyph.fill((*rgb, 255))
        return glyph

    def look_at(self, surface, x, y):
        return self.drawn.get(tuple(surface.get_at((x, y)))[:3])


def test_text_area_characters_take_their_meanings_look():
    pygame = pytest.importorskip("pygame")
    text = "ab cd"
    content = SemanticTextContent(
        content_revision=1,
        rows=1,
        columns=6,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=1,
        viewport_columns=6,
        flags=SemanticContentFlag(0),
        primary_key=0,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1, 0, 0, 1, 6,
                SemanticTextRole.CONTENT,
                SemanticTextState(0),
                text,
                (StyleRun(0, 2, TextStyle.HEADING), StyleRun(3, 2, TextStyle.LINK)),
            ),
        ),
    )
    area = TextAreaDraw(32, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 6, 1), content)
    surface = pygame.Surface((60, 10))
    surface.fill((184, 190, 201))
    font = _StyleFont(pygame)
    composite_draw_plane_result(
        pygame, surface, _plane(_region(area, cols=6, rows=1)), font, 10, 10
    )
    heading = REFERENCE_TEXT_THEME[TextStyle.HEADING]
    link = REFERENCE_TEXT_THEME[TextStyle.LINK]
    looks = [font.look_at(surface, 10 * slot + 1, 5) for slot in range(5)]
    assert looks[0] == ("a", heading.color, True, False)
    assert looks[1] == ("b", heading.color, True, False)
    assert looks[2][0] == " " or looks[2] is None
    assert looks[3] == ("c", link.color, False, False)
    assert looks[4] == ("d", link.color, False, False)
    # Links are underlined across their slots; plain and heading text is not.
    underline_y = 10 - 2
    assert tuple(surface.get_at((35, underline_y)))[:3] == link.underline
    assert tuple(surface.get_at((45, underline_y)))[:3] == link.underline
    assert tuple(surface.get_at((5, underline_y)))[:3] != link.underline
    # The font is left as it was found.
    assert not font.bold and not font.italic


def test_text_area_line_number_gutter_paints_offsets_hits_and_partial_repaints():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.appearance import FLOWING_APPEARANCE, REFERENCE_APPEARANCE
    from rich_terminal.pygame_view import TextHitTarget, TextPosition

    content = SemanticTextContent(
        content_revision=4,
        rows=12,
        columns=10,
        viewport_row=8,
        viewport_column=0,
        viewport_rows=3,
        viewport_columns=6,
        flags=SemanticContentFlag.LINE_NUMBERS,
        primary_key=10,
        primary_offset=2,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                9, 8, 0, 1, 10, SemanticTextRole.CONTENT, SemanticTextState(0),
                "link", (StyleRun(0, 4, TextStyle.LINK),),
            ),
            SemanticTextItem(
                10, 9, 0, 1, 10, SemanticTextRole.CONTENT, SemanticTextState(0),
                "active",
            ),
        ),
        gutter_cols=4,
    )
    area = TextAreaDraw(
        33, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 10, 3), content
    )
    plane = _plane(_region(area, cols=10, rows=3))

    for appearance in (REFERENCE_APPEARANCE, FLOWING_APPEARANCE):
        surface = pygame.Surface((100, 30))
        surface.fill((0, 0, 0))
        font = _StyleFont(pygame)
        result = composite_draw_plane_result(
            pygame, surface, plane, font, 10, 10, appearance=appearance
        )
        (target,) = [e for e in result.hit_entries if isinstance(e, TextHitTarget)]
        # Full control rect includes the 4-cell (40px) gutter; text slots start at x=40.
        assert target.rect == PixelRect(0, 0, 100, 30)
        assert target.anchor_left == 40
        assert target.anchor_width == 60
        # Text glyph 'l' starts at text slot 0 (x=40), NOT x=0.
        link = REFERENCE_TEXT_THEME[TextStyle.LINK]
        assert font.look_at(surface, 41, 5) == ("l", link.color, False, False)
        assert font.look_at(surface, 1, 5) is None
        # Clicking in the gutter clamps to column 0 of that row and never follows links.
        assert target.position_at(15, 5) == TextPosition(9, 0)
        assert target.link_at(15, 5) is None
        assert target.link_at(45, 5) == TextPosition(9, 0)
        assert target.position_at(55, 15) == TextPosition(10, 1)
        # Active row (row 9 -> line "10") uses the accent color in the gutter;
        # non-active row (row 8 -> line "9") uses muted text.
        expected_accent = appearance.accent if appearance.flowing else (78, 139, 246)
        row8_looks = {
            font.look_at(surface, x, y)
            for x in range(1, 39)
            for y in range(0, 10)
        } - {None}
        row9_looks = {
            font.look_at(surface, x, y)
            for x in range(1, 39)
            for y in range(10, 20)
        } - {None}
        assert ("9", (157, 168, 184), False, False) in row8_looks
        assert ("1", expected_accent, False, False) in row9_looks
        assert ("0", expected_accent, False, False) in row9_looks

        # Partial repaint over just the gutter/text boundary matches a full paint.
        partial = pygame.Surface((100, 30))
        partial.fill((0, 0, 0))
        partial.set_clip(pygame.Rect(0, 0, 50, 30))
        composite_draw_plane_result(
            pygame, partial, plane, font, 10, 10, appearance=appearance
        )
        partial.set_clip(pygame.Rect(50, 0, 50, 30))
        composite_draw_plane_result(
            pygame, partial, plane, font, 10, 10, appearance=appearance
        )
        partial.set_clip(None)
        assert pygame.image.tobytes(partial, "RGB") == pygame.image.tobytes(surface, "RGB")


# --- Item views ----------------------------------------------------------------

from rich_terminal.pygame_view import ItemHitTarget  # noqa: E402
from rich_terminal.retained_view import ItemViewDraw  # noqa: E402
from rich_terminal.semantic_items import (  # noqa: E402
    ItemColumn,
    ItemColumnKind,
    ItemField,
    ItemRole,
    ItemState,
    ItemViewContent,
    ItemViewRole,
    ViewItem,
)


def _view_item(key, ordinal, *texts, parent=0, depth=0, state=0, role=ItemRole.ITEM):
    return ViewItem(key, parent, ordinal, depth, ItemState(state), role,
                    tuple(ItemField(text) for text in texts))


def _tree_view(*, state=VISIBLE | ENABLED):
    S = ItemState
    content = ItemViewContent(
        8, ItemViewRole.TREE, 0, (ItemColumn(ItemColumnKind.TEXT),), 4, 0, 4,
        (
            _view_item(1, 0, "/", state=S.EXPANDABLE | S.EXPANDED),
            _view_item(2, 1, "docs", parent=1, depth=1, state=S.EXPANDABLE),
            _view_item(3, 2, "notes.md", parent=1, depth=1, state=S.SELECTED),
            _view_item(4, 3, "locked", parent=1, depth=1, state=S.UNAVAILABLE),
        ),
    )
    return ItemViewDraw(50, state, 0, 0, ObjectBounds(0, 0, 20, 6), content)


def test_item_view_paints_one_row_per_item_and_maps_its_parts():
    pygame = pytest.importorskip("pygame")
    surface, result = _render(pygame, _plane(_region(_tree_view())))
    (target,) = [e for e in result.hit_entries if isinstance(e, ItemHitTarget)]
    assert target.identity == ControlIdentity(11, 7, 50)
    assert target.content_revision == 8
    assert target.rect == PixelRect(0, 0, 200, 60)
    assert [part.item_key for part in target.items] == [1, 2, 3, 4]
    # Rows are ten pixels tall.  "/" is expanded: its mark collapses it.
    assert target.item_at(5, 5) == ("collapse", 1)
    assert target.item_at(60, 5) == ("select", 1)
    # "docs" is indented one level and collapsed.
    assert target.item_at(25, 15) == ("expand", 2)
    assert target.item_at(5, 15) == ("select", 2)
    assert target.item_at(60, 25) == ("select", 3)
    # An unavailable item and the space below the items name nothing.
    assert target.item_at(60, 35) is None
    assert target.item_at(60, 45) is None
    # The selected row is filled.
    assert surface.get_at((150, 25))[:3] == (32, 49, 72)
    assert _resolve(result, 60, 25) is target
    assert result.hit_targets == ()


def test_item_view_heads_table_columns_and_maps_check_boxes():
    pygame = pytest.importorskip("pygame")
    S = ItemState
    content = ItemViewContent(
        3, ItemViewRole.TABLE, 0,
        (ItemColumn(ItemColumnKind.TEXT, "Name"), ItemColumn(ItemColumnKind.NUMBER, "Size")),
        2, 0, 2,
        (
            _view_item(7, 0, "large.txt", "2K", state=S.CHECKABLE | S.CHECKED),
            _view_item(8, 1, "notes.md", "54"),
        ),
    )
    draw = ItemViewDraw(51, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 4), content)
    _surface, result = _render(pygame, _plane(_region(draw)))
    (target,) = [e for e in result.hit_entries if isinstance(e, ItemHitTarget)]
    # Row 0 is the header; the items follow.
    assert target.item_at(60, 5) is None
    assert target.item_at(5, 15) == ("check", 7)
    assert target.item_at(60, 15) == ("select", 7)
    assert target.item_at(60, 25) == ("select", 8)


def test_a_disabled_item_view_is_a_surface_without_item_targets():
    pygame = pytest.importorskip("pygame")
    _surface, result = _render(pygame, _plane(_region(_tree_view(state=VISIBLE))))
    assert not any(isinstance(e, ItemHitTarget) for e in result.hit_entries)
    assert [e.control_id for e in result.hit_entries if isinstance(e, ControlSurface)] == [50]
    assert _resolve(result, 60, 25) is None


def _ink(surface, col, row, background):
    """Whether cell (COL, ROW) shows anything other than BACKGROUND between
    its top and bottom pixel rows, where a card's border may run; cells are
    ten pixels square and the test font draws a glyph as one pixel."""

    return any(
        tuple(surface.get_at((x, y)))[:3] != background
        for x in range(col * 10, col * 10 + 10)
        for y in range(row * 10 + 1, row * 10 + 9)
    )


def test_section_rule_and_focus_mark_keep_the_section_and_item_targets():
    pygame = pytest.importorskip("pygame")
    content = ItemViewContent(
        1, ItemViewRole.SECTIONS, 0, (ItemColumn(ItemColumnKind.TEXT),), 2, 0, 2,
        (_view_item(1, 0, "Running", role=ItemRole.SECTION),
         _view_item(2, 1, "Pad", parent=1, depth=1, state=ItemState.SELECTED)),
    )
    draw = ItemViewDraw(52, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 6), content)
    plain, before = _render(pygame, _plane(_region(draw)))
    focused, after = _render(pygame, _plane(_region(replace(
        draw, state=draw.state | ControlState.SELECTED))))
    assert before.hit_entries == after.hit_entries
    assert plain.get_at((180, 5)) != plain.get_at((180, 4))
    assert plain.get_at((5, 15)) != focused.get_at((5, 15))
    assert plain.get_at((15, 15))[:3] == (32, 49, 72)
    assert focused.get_at((15, 15))[:3] == (42, 75, 122)


def test_selected_card_links_keep_their_underline_and_gain_contrast():
    pygame = pytest.importorskip("pygame")
    link = ItemField("File", (StyleRun(0, 4, TextStyle.LINK),))
    content = ItemViewContent(
        1, ItemViewRole.CARDS, 0, (ItemColumn(ItemColumnKind.TEXT),), 2, 0, 2,
        (replace(_view_item(1, 0, "File", state=ItemState.SELECTED), fields=(link,)),
         replace(_view_item(2, 1, "File"), fields=(link,))),
    )
    draw = ItemViewDraw(52, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 6), content)
    surface, _ = _render(pygame, _plane(_region(draw)))
    assert surface.get_at((15, 18))[:3] == REFERENCE_TEXT_THEME[TextStyle.LINK].underline
    assert surface.get_at((15, 8))[:3] == (162, 204, 252)
    # The test font inks just the first pixel of each ten-pixel slot.
    assert surface.get_at((10, 5))[:3] == (162, 204, 252)


def test_selected_print_card_styles_use_paper_ink_on_blue():
    from rich_terminal.appearance import PRINT_APPEARANCE
    pygame = pytest.importorskip("pygame")
    values = (TextStyle.HEADING, TextStyle.STRONG, TextStyle.CODE, TextStyle.LINK, TextStyle.ERROR)
    fields = tuple(ItemField("A", (StyleRun(0, 1, meaning),)) for meaning in values)
    item = replace(_view_item(1, 0, "A", state=ItemState.SELECTED), fields=fields)
    content = ItemViewContent(1, ItemViewRole.CARDS, 0,
                              (ItemColumn(ItemColumnKind.TEXT),) * len(values), 1, 0, 1, (item,))
    draw = ItemViewDraw(52, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 6), content)
    surface = pygame.Surface((300, 200))
    composite_draw_plane_result(
        pygame, surface, _plane(_region(draw)), _GlyphFont(pygame), 10, 10,
        control_font=_ControlFont(pygame), appearance=PRINT_APPEARANCE,
    )
    for row in range(len(values)):
        colors = {tuple(surface.get_at((x, row * 10 + y)))[:3]
                  for y in range(10) for x in range(10, 42)}
        assert colors == {PRINT_APPEARANCE.selection, PRINT_APPEARANCE.surface}


@pytest.mark.parametrize("look", ("reference", "flowing", "console", "print"))
def test_open_menu_fits_nine_commands_and_separators_in_a_short_pane(look):
    from rich_terminal.appearance import get_appearance
    pygame = pytest.importorskip("pygame")
    bar = _menu_bar(bounds=ObjectBounds(0, 0, 47, 2))
    entries = tuple(MenuSeparatorDraw(10 + i, VISIBLE, i) if i in (2, 5, 8) else _item(10 + i, i, "Command")
                    for i in range(12))
    bar = replace(bar, menus=(replace(bar.menus[0], entries=entries),))
    surface = pygame.Surface((470, 399))
    result = composite_draw_plane_result(
        pygame, surface, _plane(_region(bar, cols=47, rows=21)), _GlyphFont(pygame), 10, 19,
        control_font=_ControlFont(pygame, height=18), appearance=get_appearance(look),
    )
    rows = [_target(result, 10 + i).rect for i in range(12) if i not in (2, 5, 8)]
    assert rows[0].top >= 38 and rows[-1].bottom < surface.get_height()
    assert all(b.top >= a.bottom for a, b in zip(rows, rows[1:]))
    assert len({r.height for r in rows}) == 1 and rows[0].height >= 18


def test_cards_take_exact_rows_wrap_their_fields_and_scroll_by_rows():
    pygame = pytest.importorskip("pygame")
    S = ItemState
    content = ItemViewContent(
        5, ItemViewRole.CARDS, 0,
        (ItemColumn(ItemColumnKind.TEXT), ItemColumn(ItemColumnKind.TEXT, wrap=True)),
        3, 0, 3,
        (
            # The text column is 16 cells: "Summarise the" / "notes".
            _view_item(1, 0, "YOU", "Summarise the notes"),
            _view_item(2, 1, "AGENT", "Three points.", state=S.SELECTED),
            _view_item(3, 2, "YOU", "ok"),
        ),
        viewport_row=1,
    )
    draw = ItemViewDraw(52, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 6), content)
    surface, result = _render(pygame, _plane(_region(draw)))
    (target,) = [e for e in result.hit_entries if isinstance(e, ItemHitTarget)]
    # The first card's header row is scrolled above the root, so its two
    # text lines take rows 0 and 1; the next cards take two rows each.
    assert [(part.item_key, part.area) for part in target.items] == [
        (1, PixelRect(0, 0, 200, 20)),
        (2, PixelRect(0, 20, 200, 40)),
        (3, PixelRect(0, 40, 200, 60)),
    ]
    assert target.item_at(60, 15) == ("select", 1)
    assert target.item_at(60, 35) == ("select", 2)
    assert target.item_at(60, 55) == ("select", 3)
    plain = tuple(surface.get_at((175, 5)))[:3]
    selected = tuple(surface.get_at((175, 25)))[:3]
    assert selected == (30, 44, 63)
    # Field 0 starts one cell in and later fields three; the hidden header
    # leaves its cell empty.
    assert not _ink(surface, 1, 0, plain)
    assert _ink(surface, 3, 0, plain) and _ink(surface, 3, 1, plain)
    assert _ink(surface, 1, 2, selected) and not _ink(surface, 7, 2, selected)
    assert _ink(surface, 3, 3, selected) and not _ink(surface, 1, 3, selected)
    assert _ink(surface, 1, 4, plain) and _ink(surface, 3, 5, plain)
    # "Summarise the" fills cells 3 to 15; the wrapped "notes" stops at 7.
    assert _ink(surface, 15, 0, plain) and not _ink(surface, 16, 0, plain)
    assert _ink(surface, 7, 1, plain) and not _ink(surface, 8, 1, plain)



def test_a_checkable_card_shows_its_box_before_its_first_field():
    pygame = pytest.importorskip("pygame")
    S = ItemState
    content = ItemViewContent(
        6, ItemViewRole.CARDS, 0,
        (ItemColumn(ItemColumnKind.TEXT, wrap=True), ItemColumn(ItemColumnKind.TEXT)),
        2, 0, 2,
        (
            # A checkable card's name is 14 cells at width 20, so
            # "Morning bulletin" breaks after "Morning".
            _view_item(1, 0, "Morning bulletin", "rss", state=S.CHECKABLE | S.CHECKED),
            _view_item(2, 1, "Evening", "atom", state=S.CHECKABLE),
        ),
    )
    draw = ItemViewDraw(53, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 6), content)
    surface, result = _render(pygame, _plane(_region(draw)))
    (target,) = [e for e in result.hit_entries if isinstance(e, ItemHitTarget)]
    assert [(part.item_key, part.area) for part in target.items] == [
        (1, PixelRect(0, 0, 200, 30)),
        (2, PixelRect(0, 30, 200, 50)),
    ]
    # Each box is one cell in on its card's first row, and a press on it
    # checks; elsewhere a press selects.
    assert target.item_at(15, 5) == ("check", 1)
    assert target.item_at(15, 35) == ("check", 2)
    assert target.item_at(15, 15) == ("select", 1)
    assert target.item_at(100, 5) == ("select", 1)
    plain = tuple(surface.get_at((175, 5)))[:3]
    # The box takes cells 1 and 2, and the name starts five cells in.
    assert _ink(surface, 1, 0, plain) and _ink(surface, 2, 0, plain)
    assert not _ink(surface, 3, 0, plain) and not _ink(surface, 4, 0, plain)
    assert _ink(surface, 5, 0, plain) and _ink(surface, 11, 0, plain)
    assert not _ink(surface, 12, 0, plain)
    # "bulletin" keeps the name's start; the box is on the first row only.
    assert _ink(surface, 5, 1, plain) and not _ink(surface, 1, 1, plain)
    # A later field is three cells in.
    assert _ink(surface, 3, 2, plain) and not _ink(surface, 1, 2, plain)
    assert _ink(surface, 1, 3, plain) and _ink(surface, 5, 3, plain)


# --- Documents ----------------------------------------------------------------

from rich_terminal.pygame_view import DocumentHitTarget  # noqa: E402
from rich_terminal.retained_view import DocumentDraw  # noqa: E402
from rich_terminal.semantic_documents import (  # noqa: E402
    BlockContainer,
    BlockKind,
    ContainerKind,
    DocumentBlock,
    DocumentContent,
    DocumentFlag,
)


def _document(*, state=VISIBLE | ENABLED):
    """A document in a root 20 cells wide and 12 rows tall, ten pixels to a
    cell: a heading on row 0, a link on row 2, a bullet item in a quote on
    row 4, code on row 6, a rule on row 8, and a figure whose picture takes
    rows 10 and 11."""

    content = DocumentContent(
        6,
        DocumentFlag(0),
        (
            DocumentBlock(1, BlockKind.HEADING, "Title", level=1),
            DocumentBlock(2, BlockKind.PARAGRAPH, "See notes.", rows_before=1,
                          runs=(StyleRun(4, 5, TextStyle.LINK),)),
            DocumentBlock(3, BlockKind.PARAGRAPH, "quoted", rows_before=1, containers=(
                BlockContainer(ContainerKind.BULLET_ITEM, 2, item_start=True),
                BlockContainer(ContainerKind.QUOTE, 2),
            )),
            DocumentBlock(4, BlockKind.CODE, "x = 1", rows_before=1),
            DocumentBlock(5, BlockKind.RULE, rows_before=1),
            DocumentBlock(6, BlockKind.FIGURE, "Cap", rows_before=1, picture_rows=2),
        ),
    )
    return DocumentDraw(60, state, 0, 0, ObjectBounds(0, 0, 20, 12), content)


def test_document_paints_its_blocks_on_their_rows_and_maps_its_links():
    pygame = pytest.importorskip("pygame")
    surface, result = _render(pygame, _plane(_region(_document())))
    (target,) = [e for e in result.hit_entries if isinstance(e, DocumentHitTarget)]
    assert target.identity == ControlIdentity(11, 7, 60)
    assert target.content_revision == 6
    assert target.rect == PixelRect(0, 0, 200, 120)
    # "notes" covers cells 4 to 8 of row 2; a press elsewhere names nothing.
    assert target.link_at(45, 25) == TextPosition(2, 4)
    assert target.link_at(85, 25) == TextPosition(2, 8)
    assert target.link_at(15, 25) is None
    assert target.link_at(45, 5) is None
    assert _resolve(result, 45, 25) is target
    assert result.hit_targets == ()
    # The document's background, except where the figure's picture goes:
    # rows 10 and 11 keep what lay beneath.
    assert tuple(surface.get_at((150, 5)))[:3] == (18, 23, 31)
    assert tuple(surface.get_at((150, 105)))[:3] == (184, 190, 201)
    assert tuple(surface.get_at((150, 115)))[:3] == (184, 190, 201)
    # Code has its background across the text area, and a rule its line.
    assert tuple(surface.get_at((150, 65)))[:3] == (26, 32, 42)
    assert tuple(surface.get_at((150, 85)))[:3] == (94, 107, 126)
    # The heading's look and underline, and the link's.
    heading = REFERENCE_TEXT_THEME[TextStyle.HEADING].color
    link = REFERENCE_TEXT_THEME[TextStyle.LINK].color
    assert tuple(surface.get_at((10, 5)))[:3] == heading
    assert tuple(surface.get_at((15, 8)))[:3] == heading
    assert tuple(surface.get_at((40, 25)))[:3] == link
    assert tuple(surface.get_at((45, 28)))[:3] == link
    # The quote's bar sits in its cell after the bullet's, and the text two
    # cells further.
    assert tuple(surface.get_at((20, 45)))[:3] == (157, 168, 184)
    assert tuple(surface.get_at((40, 45)))[:3] == (239, 243, 249)


def test_a_page_marks_its_break_beside_its_label():
    pygame = pytest.importorskip("pygame")
    content = DocumentContent(
        7,
        DocumentFlag(0),
        (
            DocumentBlock(1, BlockKind.PAGE, "iv"),
            DocumentBlock(2, BlockKind.PARAGRAPH, "text", rows_before=1),
            DocumentBlock(3, BlockKind.PAGE, rows_before=1),
        ),
    )
    draw = DocumentDraw(60, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 12), content)
    surface, _result = _render(pygame, _plane(_region(draw)))
    rule = (94, 107, 126)
    # "iv" takes cells 0 and 1 of row 0, muted; cell 2 is left clear, and a
    # line runs from cell 3 to the root's edge through the row's middle.
    assert tuple(surface.get_at((25, 5)))[:3] == (18, 23, 31)
    assert tuple(surface.get_at((35, 5)))[:3] == rule
    assert tuple(surface.get_at((195, 5)))[:3] == rule
    assert tuple(surface.get_at((35, 2)))[:3] == (18, 23, 31)
    # A page with no label is a line across the whole row (row 4).
    assert tuple(surface.get_at((5, 45)))[:3] == rule
    assert tuple(surface.get_at((195, 45)))[:3] == rule
    # Right to left, the label sits at the right and the line runs to its
    # left, one cell clear of it.
    rtl = DocumentContent(8, DocumentFlag.DIRECTION_RTL, (DocumentBlock(1, BlockKind.PAGE, "iv"),))
    draw = DocumentDraw(60, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 20, 12), rtl)
    surface, _result = _render(pygame, _plane(_region(draw)))
    assert tuple(surface.get_at((5, 5)))[:3] == rule
    assert tuple(surface.get_at((165, 5)))[:3] == rule
    assert tuple(surface.get_at((175, 5)))[:3] == (18, 23, 31)


def test_a_disabled_document_is_a_surface_without_links():
    pygame = pytest.importorskip("pygame")
    _surface, result = _render(pygame, _plane(_region(_document(state=VISIBLE))))
    assert not any(isinstance(e, DocumentHitTarget) for e in result.hit_entries)
    assert [e.control_id for e in result.hit_entries if isinstance(e, ControlSurface)] == [60]
    assert _resolve(result, 45, 25) is None


def test_text_grid_marked_indicator_and_item_view_empty_text_and_sections_header():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.appearance import FLOWING_APPEARANCE, REFERENCE_APPEARANCE
    from rich_terminal.semantic_items import ItemViewFlag

    grid_content = SemanticTextContent(
        content_revision=2,
        rows=1,
        columns=2,
        viewport_row=0,
        viewport_column=0,
        viewport_rows=1,
        viewport_columns=2,
        flags=SemanticContentFlag.READ_ONLY,
        primary_key=0,
        primary_offset=0,
        anchor_key=0,
        anchor_offset=0,
        items=(
            SemanticTextItem(
                1, 0, 0, 1, 1, SemanticTextRole.CONTENT,
                SemanticTextState.MARKED, "5",
            ),
            SemanticTextItem(
                2, 0, 1, 1, 1, SemanticTextRole.CONTENT,
                SemanticTextState(0), "6",
            ),
        ),
    )
    grid = TextGridDraw(71, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 6, 1), grid_content)
    for appearance in (REFERENCE_APPEARANCE, FLOWING_APPEARANCE):
        surf = pygame.Surface((60, 14))
        surf.fill((0, 0, 0))
        composite_draw_plane_result(
            pygame, surf, _plane(_region(grid, cols=6, rows=1)),
            _StyleFont(pygame), 10, 14, appearance=appearance,
        )
        accent = appearance.accent if appearance.flowing else (78, 139, 246)
        marked_cell = {
            tuple(surf.get_at((x, y)))[:3]
            for x in range(1, 29)
            for y in range(10, 13)
        }
        plain_cell = {
            tuple(surf.get_at((x, y)))[:3]
            for x in range(31, 59)
            for y in range(10, 13)
        }
        assert accent in marked_cell
        assert accent not in plain_cell

    # Empty ITEM_VIEW with SECTIONS/TABLE header and multiline wrapped empty_text.
    empty_view = ItemViewContent(
        content_revision=9,
        role=ItemViewRole.SECTIONS,
        flags=ItemViewFlag.HAS_EMPTY_TEXT,
        columns=(
            ItemColumn(ItemColumnKind.TEXT, "2026-12-16"),
            ItemColumn(ItemColumnKind.NUMBER, "0"),
        ),
        item_total=0,
        viewport_first=0,
        viewport_count=0,
        items=(),
        empty_text="No entries for this day",
    )
    iv = ItemViewDraw(72, VISIBLE | ENABLED, 0, 0, ObjectBounds(0, 0, 18, 6), empty_view)
    plane = _plane(_region(iv, cols=18, rows=6))
    font = _StyleFont(pygame)
    full = pygame.Surface((180, 60))
    full.fill((0, 0, 0))
    result = composite_draw_plane_result(pygame, full, plane, font, 10, 10)
    (target,) = [e for e in result.hit_entries if isinstance(e, ItemHitTarget)]
    assert target.items == ()
    # Header row 0 draws the title ("2026-12-16") and right-aligned count ("0").
    header_chars = {
        look[0]
        for x in range(180)
        for y in range(10)
        if (look := font.look_at(full, x, y)) is not None
    }
    assert {"2", "0", "6", "-"} <= header_chars
    # Empty text wraps inside rows 2..5 in muted color.
    body_looks = {
        font.look_at(full, x, y)
        for x in range(180)
        for y in range(20, 60)
    } - {None}
    assert any(look[0] == "N" and look[1] == (157, 168, 184) for look in body_looks)
    # Partial repaint matches full paint byte-for-byte.
    partial = pygame.Surface((180, 60))
    partial.fill((0, 0, 0))
    partial.set_clip(pygame.Rect(0, 0, 90, 60))
    composite_draw_plane_result(pygame, partial, plane, font, 10, 10)
    partial.set_clip(pygame.Rect(90, 0, 90, 60))
    composite_draw_plane_result(pygame, partial, plane, font, 10, 10)
    partial.set_clip(None)
    assert pygame.image.tobytes(partial, "RGB") == pygame.image.tobytes(full, "RGB")
