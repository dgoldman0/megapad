# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Host material geometry, clipping and bounded allocation contracts."""

from dataclasses import FrozenInstanceError
from types import SimpleNamespace

import pytest

from rich_terminal import appearance
from rich_terminal.appearance import (
    APPEARANCE_NAMES,
    Appearance,
    CONSOLE_APPEARANCE,
    CONSOLE_LAYOUT_METRICS,
    CONSOLE_PANE_ACCENTS,
    FLOWING_APPEARANCE,
    PRINT_APPEARANCE,
    PRINT_LAYOUT_METRICS,
    REFERENCE_APPEARANCE,
    get_appearance,
    paint_channel,
)


def _rect(left, top, width, height):
    return SimpleNamespace(left=left, top=top, width=width, height=height,
                           right=left + width, bottom=top + height)


def test_appearance_is_immutable_and_names_are_explicit():
    assert get_appearance("reference") is REFERENCE_APPEARANCE
    assert get_appearance("flowing") is FLOWING_APPEARANCE
    assert hash(FLOWING_APPEARANCE) == hash(get_appearance("flowing"))
    with pytest.raises(FrozenInstanceError):
        FLOWING_APPEARANCE.name = "other"
    with pytest.raises(ValueError, match="unknown appearance"):
        get_appearance("unknown")
    with pytest.raises(ValueError, match="immutable RGB tuple"):
        Appearance("custom", accent=[1, 2, 3])


@pytest.mark.parametrize("radius", [0, 3, 12, 32])
@pytest.mark.parametrize("size", [(2, 2), (3, 4), (23, 15), (80, 56)])
def test_channel_partial_paints_equal_one_complete_paint(radius, size):
    pygame = pytest.importorskip("pygame")
    complete = pygame.Surface((100, 70))
    partial = pygame.Surface((100, 70))
    complete.fill((3, 5, 7))
    partial.fill((3, 5, 7))
    rect = _rect(7, 5, *size)
    kwargs = dict(radius=radius, border=(73, 94, 103), highlight=(114, 140, 148))
    paint_channel(pygame, complete, rect, (12, 20, 25), **kwargs)
    # Irregular damage strips cut through both curved corners and straight
    # edges.  Each must sample the same atlas coordinates as the full paint.
    for left, right in zip((0, 9, 21, 47, 100), (9, 21, 47, 100)):
        partial.set_clip(pygame.Rect(left, 0, right - left, 70))
        paint_channel(pygame, partial, rect, (12, 20, 25), **kwargs)
    assert pygame.image.tobytes(partial, "RGBA") == pygame.image.tobytes(complete, "RGBA")


def test_channel_has_antialiased_edges_and_stays_inside_its_bounds():
    pygame = pytest.importorskip("pygame")
    surface = pygame.Surface((50, 40), flags=pygame.SRCALPHA)
    paint_channel(pygame, surface, _rect(5, 5, 40, 30), (80, 180, 160), radius=14)
    assert any(0 < surface.get_at((x, y)).a < 255 for y in range(5, 15) for x in range(5, 15))
    assert all(surface.get_at((x, y)).a == 0 for y in range(40) for x in range(50)
               if x < 5 or x >= 45 or y < 5 or y >= 35)


@pytest.mark.parametrize("fill", [(12, 20, 25, 255), (80, 180, 160, 160)])
def test_atlas_flat_centre_and_edge_strips_preserve_exact_rgba(fill):
    pygame = pytest.importorskip("pygame")
    radius = 12
    atlas = appearance._channel_atlas(pygame, radius, fill, None, None)
    centre = radius + 1
    # These patches are stretched independently.  Attenuation in a strip but
    # not its neighbouring centre produces a visible rectangular seam even
    # though both should have the same flat material colour and opacity.
    points = ((centre, centre), (centre, 4), (4, centre),
              (centre, atlas.get_height() - 5), (atlas.get_width() - 5, centre))
    assert all(tuple(atlas.get_at(point)) == fill for point in points)


def test_extreme_logical_geometry_only_allocates_visible_strips():
    pygame = pytest.importorskip("pygame")
    surface = pygame.Surface((40, 24))
    surface.fill((1, 2, 3))
    surface.set_clip(pygame.Rect(3, 4, 17, 13))
    paint_channel(pygame, surface, _rect(-(1 << 60), -(1 << 60), 1 << 62, 1 << 62),
                  (12, 20, 25), radius=1 << 50, border=(70, 90, 100))
    assert tuple(surface.get_at((10, 10)))[:3] == (12, 20, 25)
    assert tuple(surface.get_at((0, 0)))[:3] == (1, 2, 3)
    assert surface.get_clip() == pygame.Rect(3, 4, 17, 13)


def test_atlas_cache_has_byte_and_entry_bounds_and_reuses_geometry():
    pygame = pytest.importorskip("pygame")
    appearance._CHANNEL_CACHE.clear()
    appearance._channel_cache_bytes = 0
    surface = pygame.Surface((120, 80))
    for index in range(160):
        paint_channel(pygame, surface, _rect(0, 0, 100, 70), (index, 20, 25),
                      radius=32, border=(70, 90, 100))
    assert len(appearance._CHANNEL_CACHE) <= appearance._CACHE_MAX_ENTRIES
    assert appearance._channel_cache_bytes <= appearance._CACHE_MAX_BYTES
    before = len(appearance._CHANNEL_CACHE), appearance._channel_cache_bytes
    # A different window width reuses the exact same small curved-edge atlas.
    paint_channel(pygame, surface, _rect(0, 0, 115, 70), (159, 20, 25),
                  radius=32, border=(70, 90, 100))
    assert (len(appearance._CHANNEL_CACHE), appearance._channel_cache_bytes) == before


class _RecordingFont:
    def __init__(self, pygame):
        self.pygame = pygame
        self.rendered = []

    def size(self, text):
        return len(text) * 3, 5

    def get_linesize(self):
        return 5

    def render(self, text, antialias, color):
        self.rendered.append((text, color))
        return self.pygame.Surface((max(1, len(text) * 3), 5), flags=self.pygame.SRCALPHA)


@pytest.mark.parametrize("vertical", [False, True])
@pytest.mark.parametrize("value", [0, 50, 100])
def test_flowing_meter_keeps_value_extent_and_original_colour(vertical, value):
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_scene import ObjectBounds, RGBA
    from rich_terminal.retained_view import MeterDraw, RetainedDrawPlane, RetainedRegionDraw

    foreground, background = (220, 65, 45), (12, 20, 25)
    meter = MeterDraw(1, 0, ObjectBounds(0, 0, 2, 2), RGBA(*foreground, 255),
                      RGBA(*background, 255), vertical, True, 0, 100, value)
    region = RetainedRegionDraw(1, 1, 1, 0, 0, 2, 2, 0, 0, 0, 0, 0, False, (meter,))
    surface = pygame.Surface((100, 60))
    font = _RecordingFont(pygame)
    composite_draw_plane_result(pygame, surface, RetainedDrawPlane(True, True, (region,)),
                                font, 50, 30, appearance=FLOWING_APPEARANCE)
    assert "".join(text for text, _ in font.rendered) == str(value)
    point = (50, 30) if value != 50 else (50, 45) if vertical else (25, 30)
    assert tuple(surface.get_at(point))[:3] == (background if value == 0 else foreground)


@pytest.mark.parametrize("enabled", [False, True])
def test_flowing_selected_tab_respects_disabled_parent_and_shortcut_contrast(enabled):
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import _DISABLED_TEXT, composite_draw_plane_result
    from rich_terminal.retained_scene import ControlState, ObjectBounds
    from rich_terminal.retained_view import RetainedDrawPlane, RetainedRegionDraw, TabDraw, TabSetDraw

    visible = ControlState.VISIBLE
    active = visible | ControlState.ENABLED
    tab = TabDraw(2, active | ControlState.SELECTED, 0, "One", "F1")
    tabs = TabSetDraw(1, active if enabled else visible, 0, 0,
                     ObjectBounds(0, 0, 10, 2), (tab,))
    region = RetainedRegionDraw(1, 1, 1, 0, 0, 10, 2, 0, 0, 0, 0, 0, False, (tabs,))
    surface = pygame.Surface((100, 40))
    font = _RecordingFont(pygame)
    result = composite_draw_plane_result(
        pygame, surface, RetainedDrawPlane(True, True, (region,)), font, 10, 20,
        appearance=FLOWING_APPEARANCE,
    )
    assert "".join(text for text, _ in font.rendered) == "OneF1"
    assert {tuple(color) for _, color in font.rendered} == {
        FLOWING_APPEARANCE.surface if enabled else _DISABLED_TEXT
    }
    assert bool(result.hit_targets) is enabled


@pytest.mark.parametrize("kind", ("tab", "menu"))
def test_button_selection_leaves_container_dividers_and_hit_geometry_intact(kind):
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_scene import ControlState, ObjectBounds
    from rich_terminal.retained_view import (
        MenuBarDraw, MenuDraw, RetainedDrawPlane, RetainedRegionDraw, TabDraw, TabSetDraw,
    )

    active = ControlState.VISIBLE | ControlState.ENABLED
    height = 40 if kind == "tab" else 7

    def render(selected):
        state = active | (ControlState.SELECTED if selected else ControlState(0))
        bounds = ObjectBounds(0, 0, 10, 1)
        if kind == "tab":
            draw = TabSetDraw(1, active, 0, 0, bounds, (TabDraw(2, state, 0, "One", ""),))
        else:
            if selected:
                state |= ControlState.OPEN
            draw = MenuBarDraw(1, active, 0, 0, bounds, (MenuDraw(2, state, 0, "One", ()),))
        region = RetainedRegionDraw(1, 1, 1, 0, 0, 10, 1, 0, 0, 0, 0, 0, False, (draw,))
        surface = pygame.Surface((100, height))
        font = _RecordingFont(pygame)
        result = composite_draw_plane_result(
            pygame, surface, RetainedDrawPlane(True, True, (region,)), font, 10, height,
            appearance=FLOWING_APPEARANCE,
        )
        return surface, result

    idle, idle_result = render(False)
    selected, selected_result = render(True)
    assert selected_result.hit_entries == idle_result.hit_entries
    assert pygame.image.tobytes(selected, "RGBA") != pygame.image.tobytes(idle, "RGBA")
    edge_rows = (0, 1, height - 2, height - 1) if kind == "tab" else (0, height - 1)
    assert all(selected.get_at((x, y)) == idle.get_at((x, y))
               for y in edge_rows for x in range(100))
    assert all(selected.get_at((x, y)) == idle.get_at((x, y))
               for x in (0, 1, 98, 99) for y in range(height))


class _EdgeFont:
    """Full-height glyphs expose material gaps otherwise hidden by font margins."""

    marker = (231, 7, 219)

    def __init__(self, pygame, *, ink):
        self.pygame = pygame
        self.ink = ink
        self.colors = []

    def size(self, text):
        return len(text) * 4, 20

    def get_linesize(self):
        return 20

    def render(self, text, antialias, color):
        self.colors.append(tuple(color)[:3])
        glyph = self.pygame.Surface((max(1, len(text) * 4), 20),
                                    flags=self.pygame.SRCALPHA)
        if self.ink:
            glyph.fill((*self.marker, 255))
        return glyph


def _edge_collection(kind, *, text=""):
    from rich_terminal.retained_scene import ControlState, ObjectBounds
    from rich_terminal.retained_view import ItemViewDraw, TextAreaDraw, TextGridDraw
    from rich_terminal.semantic_content import (
        SemanticContentFlag, SemanticTextContent, SemanticTextItem,
        SemanticTextRole, SemanticTextState,
    )
    from rich_terminal.semantic_items import ItemColumn, ItemColumnKind, ItemViewContent, ItemViewRole

    bounds = ObjectBounds(0, 0, 10, 1)
    state = ControlState.VISIBLE | ControlState.ENABLED
    if kind == "items":
        content = ItemViewContent(1, ItemViewRole.LIST, 0,
                                  (ItemColumn(ItemColumnKind.TEXT),), 0, 0, 0, ())
        return ItemViewDraw(1, state, 0, 0, bounds, content)
    items = (() if not text else
             (SemanticTextItem(1, 0, 0, 1, 1, SemanticTextRole.CONTENT,
                               SemanticTextState(0), text),))
    content = SemanticTextContent(1, 1, 1, 0, 0, 1, 1,
                                  SemanticContentFlag.READ_ONLY,
                                  1 if items else 0, 0, 0, 0, items)
    draw_type = TextAreaDraw if kind == "area" else TextGridDraw
    return draw_type(1, state, 0, 0, bounds, content)


def _render_edge_draw(pygame, draw, font):
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_view import RetainedDrawPlane, RetainedRegionDraw

    surface = pygame.Surface((100, 20))
    surface.fill(FLOWING_APPEARANCE.surface)
    region = RetainedRegionDraw(1, 1, 1, 0, 0, 10, 1, 0, 0, 0, 0, 0, False, (draw,))
    composite_draw_plane_result(pygame, surface, RetainedDrawPlane(True, True, (region,)),
                                font, 10, 20, appearance=FLOWING_APPEARANCE)
    return surface


@pytest.mark.parametrize("kind", ("area", "grid", "items"))
def test_zero_inset_collection_roots_keep_decoration_out_of_the_text_interior(kind):
    pygame = pytest.importorskip("pygame")
    surface = _render_edge_draw(pygame, _edge_collection(kind), _EdgeFont(pygame, ink=False))
    # One perimeter pixel and the shallow top highlight may remain.  A curved
    # outline must not occupy the interior of these unpadded text viewports.
    assert all(tuple(surface.get_at((x, y)))[:3] == FLOWING_APPEARANCE.surface
               for y in range(2, 19) for x in range(1, 99))


@pytest.mark.parametrize("kind", ("selected_grid", "readout"))
def test_edge_text_retains_contrasting_material_without_moving_its_slots(kind):
    pygame = pytest.importorskip("pygame")
    from rich_terminal.retained_scene import ObjectBounds, RGBA
    from rich_terminal.retained_view import ReadoutDraw

    text = "W" * 24
    foreground = FLOWING_APPEARANCE.surface
    if kind == "selected_grid":
        draw = _edge_collection("grid", text=text)
    else:
        draw = ReadoutDraw(1, 0, ObjectBounds(0, 0, 10, 1),
                           RGBA(*foreground, 255), RGBA(*FLOWING_APPEARANCE.accent, 255), text)
    underlay = _render_edge_draw(pygame, draw, _EdgeFont(pygame, ink=False))
    font = _EdgeFont(pygame, ink=True)
    ink = _render_edge_draw(pygame, draw, font)
    occupied = {(x, y) for y in range(20) for x in range(100)
                if tuple(ink.get_at((x, y)))[:3] == font.marker}
    assert occupied == {(x, y) for y in range(20) for x in range(2, 98)}
    assert set(font.colors) == {foreground}
    # Check the fill beneath every painted glyph pixel, including the top and
    # bottom corners of both edge characters.  Transparent capsule corners
    # previously exposed the same dark surface used for selected text.
    assert all(sum(abs(channel - foreground[index])
                   for index, channel in enumerate(tuple(underlay.get_at(point))[:3])) > 200
               for point in occupied)


def test_console_and_print_appearances_and_layout_metrics():
    assert APPEARANCE_NAMES == ("reference", "flowing", "console", "print")
    assert get_appearance("console") is CONSOLE_APPEARANCE
    assert get_appearance("print") is PRINT_APPEARANCE
    assert CONSOLE_APPEARANCE.is_console and not CONSOLE_APPEARANCE.is_light
    assert PRINT_APPEARANCE.is_print and PRINT_APPEARANCE.is_light
    assert CONSOLE_APPEARANCE.layout_metrics == CONSOLE_LAYOUT_METRICS
    assert PRINT_APPEARANCE.layout_metrics == PRINT_LAYOUT_METRICS
    assert len(CONSOLE_PANE_ACCENTS) == 5
    assert CONSOLE_APPEARANCE.pane_accent(0) == CONSOLE_PANE_ACCENTS[0]
    assert CONSOLE_APPEARANCE.pane_accent(5) == CONSOLE_PANE_ACCENTS[0]
    assert hash(CONSOLE_APPEARANCE) == hash(get_appearance("console"))
    assert hash(PRINT_APPEARANCE) == hash(get_appearance("print"))


@pytest.mark.parametrize("border_width", [1.0, 1.5, 2.0])
def test_channel_custom_border_width_partial_paint_parity(border_width):
    pygame = pytest.importorskip("pygame")
    complete = pygame.Surface((96, 48))
    partial = pygame.Surface((96, 48))
    complete.fill((6, 9, 15))
    partial.fill((6, 9, 15))
    rect = _rect(6, 6, 80, 36)
    kwargs = dict(
        radius=18,
        border=(106, 219, 234),
        border_width=border_width,
    )
    paint_channel(pygame, complete, rect, (12, 18, 27), **kwargs)
    for left, right in zip((0, 14, 35, 68, 96), (14, 35, 68, 96)):
        partial.set_clip(pygame.Rect(left, 0, right - left, 48))
        paint_channel(pygame, partial, rect, (12, 18, 27), **kwargs)
    assert pygame.image.tobytes(partial, "RGBA") == pygame.image.tobytes(complete, "RGBA")


def test_discover_look_fonts_is_safe_and_explicit():
    from rich_terminal.font_set import discover_look_fonts

    for look in ("reference", "flowing"):
        assert discover_look_fonts(look).keys() <= {"control"}
    for look in APPEARANCE_NAMES:
        found = discover_look_fonts(look)
        assert isinstance(found, dict)
        assert all(path.is_file() for path in found.values())


def test_console_pane_accents_depend_only_on_order_never_titles():
    from rich_terminal.look_console import build_pane_accents
    from rich_terminal.retained_scene import ObjectBounds
    from rich_terminal.retained_view import PaneDraw, RetainedDrawPlane, RetainedRegionDraw

    p1 = PaneDraw(10, 0, ObjectBounds(0, 0, 40, 20), 101, ObjectBounds(3, 1, 37, 18), "Daybook", True)
    p2 = PaneDraw(11, 0, ObjectBounds(43, 0, 40, 20), 102, ObjectBounds(3, 1, 37, 18), "Pad", False)
    p3 = PaneDraw(12, 0, ObjectBounds(0, 22, 40, 20), 103, ObjectBounds(3, 1, 37, 18), "Files", False)
    chrome = RetainedRegionDraw(1, 1, 1, 0, 0, 100, 44, 0, 0, 0, 0, 0, False, (p1, p2, p3), ground=True)
    r1 = RetainedRegionDraw(1, 1, 101, 3, 1, 37, 18, 3, 1, 37, 18, 1, True, ())
    r2 = RetainedRegionDraw(1, 1, 102, 46, 1, 37, 18, 46, 1, 37, 18, 1, True, ())
    r3 = RetainedRegionDraw(1, 1, 103, 3, 23, 37, 18, 3, 23, 37, 18, 1, True, ())
    plane = RetainedDrawPlane(True, True, (chrome, r1, r2, r3))
    accents = build_pane_accents(plane, CONSOLE_APPEARANCE)
    assert accents.for_pane(chrome, p1, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[0]
    assert accents.for_pane(chrome, p2, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[1]
    assert accents.for_pane(chrome, p3, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[2]
    assert accents.for_region(r1, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[0]
    assert accents.for_region(r2, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[1]
    assert accents.for_region(r3, CONSOLE_APPEARANCE) == CONSOLE_PANE_ACCENTS[2]


def test_console_pane_curved_frame_partial_paint_equals_full_paint_and_spares_content():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import (
        PixelRect,
        composite_draw_plane_result,
        repaint_draw_plane_area,
        retained_plane_layout,
    )
    from rich_terminal.retained_scene import ObjectBounds
    from rich_terminal.retained_view import PaneDraw, RetainedDrawPlane, RetainedRegionDraw

    pygame.font.init()
    font = pygame.font.Font(None, 18)
    cell_w, cell_h = 10, 20
    pane = PaneDraw(
        1, 0, ObjectBounds(0, 0, 44, 24), 2, ObjectBounds(3, 1, 41, 22), "Pad", True
    )
    chrome = RetainedRegionDraw(1, 1, 1, 0, 0, 44, 24, 0, 0, 0, 0, 0, False, (pane,))
    plane = RetainedDrawPlane(True, True, (chrome,))

    sentinel = (7, 13, 19)
    full = pygame.Surface((440, 480))
    partial = pygame.Surface((440, 480))
    full.fill(sentinel)
    partial.fill(sentinel)

    composite_draw_plane_result(
        pygame, full, plane, font, cell_w, cell_h, control_font=font, appearance=CONSOLE_APPEARANCE
    )
    layout = retained_plane_layout(
        pygame, plane, 440, 480, cell_w, cell_h, control_font=font, appearance=CONSOLE_APPEARANCE
    )
    for x0, x1 in zip((0, 17, 63, 210, 385, 440), (17, 63, 210, 385, 440)):
        for y0, y1 in zip((0, 29, 140, 415, 480), (29, 140, 415, 480)):
            repaint_draw_plane_area(
                pygame, partial, plane, font, cell_w, cell_h,
                PixelRect(x0, y0, x1, y1), layout=layout, control_font=font,
                appearance=CONSOLE_APPEARANCE,
            )
    assert pygame.image.tobytes(partial, "RGBA") == pygame.image.tobytes(full, "RGBA")
    # Content hole (cols 3..44, rows 1..23 -> x 30..440, y 20..460) stays untouched.
    assert tuple(full.get_at((30, 20)))[:3] == sentinel
    assert tuple(full.get_at((220, 240)))[:3] == sentinel
    # Left rail and top cap carry the first Console pane accent (Cyan).
    assert tuple(full.get_at((3, 80)))[:3] == CONSOLE_PANE_ACCENTS[0].accent
    assert tuple(full.get_at((420, 4)))[:3] == CONSOLE_PANE_ACCENTS[0].accent


def test_console_item_view_uses_two_row_height_when_negotiated_and_fits():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_scene import ControlState, ObjectBounds
    from rich_terminal.retained_view import ItemViewDraw, RetainedDrawPlane, RetainedRegionDraw
    from rich_terminal.semantic_items import (
        ItemColumn, ItemColumnKind, ItemField, ItemRole, ItemState,
        ItemViewContent, ItemViewRole, ViewItem,
    )

    pygame.font.init()
    font = pygame.font.Font(None, 16)
    items = (
        ViewItem(1, 0, 0, 0, ItemState.SELECTED, ItemRole.ITEM, (ItemField("notes.md"), ItemField("Markdown"))),
        ViewItem(2, 0, 1, 0, ItemState(0), ItemRole.ITEM, (ItemField("example.f"), ItemField("Forth"))),
    )
    content = ItemViewContent(
        1, ItemViewRole.LIST, 0,
        (ItemColumn(ItemColumnKind.TEXT), ItemColumn(ItemColumnKind.TEXT)),
        2, 0, 2, items,
    )
    draw = ItemViewDraw(1, ControlState.VISIBLE | ControlState.ENABLED, 0, 0, ObjectBounds(0, 0, 24, 6), content)
    region = RetainedRegionDraw(1, 1, 1, 0, 0, 24, 6, 0, 0, 0, 0, 0, False, (draw,))
    surface = pygame.Surface((240, 120))
    result = composite_draw_plane_result(
        pygame, surface, RetainedDrawPlane(True, True, (region,)), font, 10, 20,
        control_font=font, appearance=CONSOLE_APPEARANCE,
    )
    target = result.hit_entries[-1]
    # Each item gets 2 cell rows = 40 px!
    assert target.items[0].area.height == 40
    assert target.items[1].area.top == 40
    assert target.items[1].area.height == 40


def test_print_pane_ink_header_and_dividers_partial_paint_parity_and_spares_content():
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import (
        PixelRect,
        composite_draw_plane_result,
        repaint_draw_plane_area,
        retained_plane_layout,
    )
    from rich_terminal.retained_scene import ObjectBounds
    from rich_terminal.retained_view import PaneDraw, RetainedDrawPlane, RetainedRegionDraw

    pygame.font.init()
    font = pygame.font.Font(None, 18)
    cell_w, cell_h = 10, 20
    pane = PaneDraw(
        1, 0, ObjectBounds(0, 0, 44, 24), 2, ObjectBounds(0, 1, 43, 22), "Pad", True
    )
    chrome = RetainedRegionDraw(1, 1, 1, 0, 0, 44, 24, 0, 0, 0, 0, 0, False, (pane,))
    plane = RetainedDrawPlane(True, True, (chrome,))

    sentinel = (7, 13, 19)
    full = pygame.Surface((440, 480))
    partial = pygame.Surface((440, 480))
    full.fill(sentinel)
    partial.fill(sentinel)

    composite_draw_plane_result(
        pygame, full, plane, font, cell_w, cell_h, control_font=font, appearance=PRINT_APPEARANCE
    )
    layout = retained_plane_layout(
        pygame, plane, 440, 480, cell_w, cell_h, control_font=font, appearance=PRINT_APPEARANCE
    )
    for x0, x1 in zip((0, 23, 89, 250, 430, 440), (23, 89, 250, 430, 440)):
        for y0, y1 in zip((0, 19, 120, 460, 480), (19, 120, 460, 480)):
            repaint_draw_plane_area(
                pygame, partial, plane, font, cell_w, cell_h,
                PixelRect(x0, y0, x1, y1), layout=layout, control_font=font,
                appearance=PRINT_APPEARANCE,
            )
    assert pygame.image.tobytes(partial, "RGBA") == pygame.image.tobytes(full, "RGBA")
    # Content hole (cols 0..43, rows 1..23 -> x 0..430, y 20..460) stays untouched.
    assert tuple(full.get_at((0, 20)))[:3] == sentinel
    assert tuple(full.get_at((200, 240)))[:3] == sentinel
    # Top band carries paper ground to the right of the ink title block, and ink bottom rule.
    assert tuple(full.get_at((350, 8)))[:3] == PRINT_APPEARANCE.surface
    assert tuple(full.get_at((350, 19)))[:3] == PRINT_APPEARANCE.border
    # Right divider band carries crisp ink line flush at outer.right - 2.
    assert tuple(full.get_at((434, 120)))[:3] == PRINT_APPEARANCE.surface
    assert tuple(full.get_at((438, 120)))[:3] == PRINT_APPEARANCE.border


def test_console_item_row_height_matches_list_stride() -> None:
    """console_item_row_height matches Akashic list.f _LST-SHOWN-AT on odd viewports."""
    from types import SimpleNamespace
    from rich_terminal.look_console import console_item_row_height

    # Odd body (18 total rows with header -> 17 body rows): list.f sends 9 rows at stride 2.
    adapted = SimpleNamespace(viewport_count=9, shown_items=lambda: [None] * 9)
    assert console_item_row_height(adapted, 18, True, CONSOLE_APPEARANCE) == 2
    assert console_item_row_height(adapted, 18, True, PRINT_APPEARANCE) == 2
    assert console_item_row_height(adapted, 18, True, REFERENCE_APPEARANCE) == 1

    # Non-adapted guest packing 17 rows into 17 body rows stays stride 1.
    dense = SimpleNamespace(viewport_count=17, shown_items=lambda: [None] * 17)
    assert console_item_row_height(dense, 18, True, CONSOLE_APPEARANCE) == 1

    # 1-row utility list clamps to stride 1 even when list_row_height=2.
    tiny = SimpleNamespace(viewport_count=1, shown_items=lambda: [None])
    assert console_item_row_height(tiny, 1, False, CONSOLE_APPEARANCE) == 1
    assert console_item_row_height(tiny, 2, True, CONSOLE_APPEARANCE) == 1


def test_inline_pane_header_on_lower_row_pane_and_closed_selected_menu() -> None:
    """Bottom-row panes (clip_y > 0) render inline MenuBar headers in Print and Console,
    and closed ControlState.SELECTED menus stay plain (only OPEN/pressed invert)."""
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_scene import ControlKind, ControlState, ObjectBounds
    from rich_terminal.retained_view import (
        MenuBarDraw,
        MenuDraw,
        PaneDraw,
        RetainedDrawPlane,
        RetainedRegionDraw,
    )

    pygame.font.init()
    font = pygame.font.Font(None, 16)
    cell_w, cell_h = 10, 20
    pane = PaneDraw(
        10, 0, ObjectBounds(0, 20, 50, 18), 2, ObjectBounds(0, 0, 49, 18), "Grid", False
    )
    chrome_region = RetainedRegionDraw(
        1, 1, 1, 0, 0, 50, 40, 0, 0, 0, 0, -3, False, (pane,),
    )
    menubar = MenuBarDraw(
        control_id=100,
        state=ControlState.VISIBLE | ControlState.ENABLED,
        order=0,
        z_order=0,
        bounds=ObjectBounds(0, 20, 49, 2),
        menus=(
            MenuDraw(
                control_id=101,
                state=ControlState.VISIBLE | ControlState.ENABLED | ControlState.SELECTED,
                order=0,
                label="File",
                entries=(),
            ),
        ),
    )
    content_region = RetainedRegionDraw(
        1, 1, 2, 0, 0, 50, 40, 0, 20, 49, 18, 0, True, (menubar,), ground=True,
    )
    plane = RetainedDrawPlane(True, True, (chrome_region, content_region))
    surf = pygame.Surface((500, 800))
    surf.fill(PRINT_APPEARANCE.surface)
    res = composite_draw_plane_result(
        pygame, surf, plane, font, cell_w, cell_h, control_font=font, appearance=PRINT_APPEARANCE
    )
    # Inline ink title block at (x=6, y=405) on the lower-row pane (row 20 -> y=400).
    assert tuple(surf.get_at((6, 405)))[:3] == PRINT_APPEARANCE.border
    # Closed ControlState.SELECTED "File" menu starts past the ink block and stays on paper ground.
    file_target = next(e for e in res.hit_entries if getattr(e, "kind", None) is ControlKind.MENU)
    assert file_target.rect.left > 40
    assert tuple(surf.get_at((file_target.rect.left + 2, file_target.rect.top + 2)))[:3] == PRINT_APPEARANCE.surface


def test_clean_taskbar_label_strips_cell_delimiters_only() -> None:
    from rich_terminal.look_console import clean_taskbar_label
    from rich_terminal.retained_scene import ControlKind, ControlState

    active = ControlState.VISIBLE | ControlState.ENABLED
    assert clean_taskbar_label("[1:Akashic Pa*]", ControlKind.TASK, active | ControlState.SELECTED) == "Akashic Pa"
    assert clean_taskbar_label("[2:Daybook~]", ControlKind.TASK, active | ControlState.MINIMIZED) == "Daybook"
    assert clean_taskbar_label("[3:Grid]", ControlKind.TASK, active) == "Grid"
    assert clean_taskbar_label("<Streams>", ControlKind.LAUNCHER, active) == "Streams"
    assert clean_taskbar_label("[Akashic Pa]", ControlKind.LAUNCHER, active) == "Akashic Pa"
    assert clean_taskbar_label("Editor", ControlKind.TASK, active) == "Editor"
    assert clean_taskbar_label("Apps", ControlKind.LAUNCHER, active) == "Apps"


@pytest.mark.parametrize("appearance_obj", (CONSOLE_APPEARANCE, PRINT_APPEARANCE))
def test_readonly_field_renders_visible_formula_box_in_console_and_print(appearance_obj) -> None:
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import composite_draw_plane_result
    from rich_terminal.retained_scene import ControlState, ObjectBounds
    from rich_terminal.retained_view import FieldDraw, RetainedDrawPlane, RetainedRegionDraw
    from rich_terminal.semantic_fields import FieldContent, FieldFlag, FieldKind, FieldRect

    pygame.font.init()
    font = pygame.font.Font(None, 16)
    content = FieldContent(
        content_revision=1,
        kind=FieldKind.TEXT,
        flags=FieldFlag.READ_ONLY,
        label_bounds=FieldRect(1, 0, 2, 1),
        value_bounds=FieldRect(4, 0, 20, 1),
        text="=42+8",
        placeholder="",
        caret=0,
        anchor=0,
        scroll=0,
    )
    draw = FieldDraw(
        control_id=10,
        state=ControlState.VISIBLE | ControlState.ENABLED,
        order=0,
        z_order=0,
        bounds=ObjectBounds(0, 0, 24, 1),
        label="A1",
        content=content,
    )
    region = RetainedRegionDraw(1, 1, 1, 0, 0, 24, 1, 0, 0, 0, 0, 0, False, (draw,))
    surf = pygame.Surface((240, 20))
    surf.fill(appearance_obj.surface)
    composite_draw_plane_result(
        pygame, surf, RetainedDrawPlane(True, True, (region,)), font, 10, 20,
        control_font=font, appearance=appearance_obj,
    )
    # Border at top edge of the value box (x=120, y=1) must contrast with surface ground.
    border_px = tuple(surf.get_at((120, 1)))[:3]
    assert border_px != appearance_obj.surface


def test_print_zero_gap_pane_edge_borders_partial_repaint_parity() -> None:
    pygame = pytest.importorskip("pygame")
    from rich_terminal.pygame_view import (
        PixelRect,
        composite_draw_plane_result,
        repaint_draw_plane_area,
        retained_plane_layout,
    )
    from rich_terminal.retained_scene import ControlKind, ControlState, ObjectBounds
    from rich_terminal.retained_view import (
        MenuBarDraw,
        MenuDraw,
        PaneDraw,
        RetainedDrawPlane,
        RetainedRegionDraw,
        TaskBarDraw,
        TaskDraw,
    )

    assert PRINT_LAYOUT_METRICS.pane_gap_cols == 0
    assert PRINT_LAYOUT_METRICS.pane_gap_rows == 0
    pygame.font.init()
    font = pygame.font.Font(None, 16)
    active = ControlState.VISIBLE | ControlState.ENABLED
    pane = PaneDraw(10, 0, ObjectBounds(0, 0, 25, 18), 2, ObjectBounds(0, 0, 25, 18), "Pad", True)
    tbar = TaskBarDraw(
        20, active, 0, 0, ObjectBounds(0, 36, 50, 2),
        (TaskDraw(21, ControlKind.TASK, active | ControlState.SELECTED, 0, ObjectBounds(0, 0, 10, 2), "Pad", ""),),
    )
    chrome = RetainedRegionDraw(1, 1, 1, 0, 0, 50, 38, 0, 0, 0, 0, -3, False, (pane, tbar), ground=True)
    mbar = MenuBarDraw(
        30, active, 0, 0, ObjectBounds(0, 0, 25, 2),
        (MenuDraw(31, active, 0, "File", ()),),
    )
    content_reg = RetainedRegionDraw(1, 1, 2, 0, 0, 50, 38, 0, 0, 25, 18, 0, True, (mbar,), ground=True)
    plane = RetainedDrawPlane(True, True, (chrome, content_reg))

    full = pygame.Surface((500, 760))
    partial = pygame.Surface((500, 760))
    full.fill(PRINT_APPEARANCE.surface)
    partial.fill(PRINT_APPEARANCE.surface)
    composite_draw_plane_result(
        pygame, full, plane, font, 10, 20, control_font=font, appearance=PRINT_APPEARANCE
    )
    layout = retained_plane_layout(
        pygame, plane, 500, 760, 10, 20, control_font=font, appearance=PRINT_APPEARANCE
    )
    for x0, x1 in zip((0, 120, 247, 255, 500), (120, 247, 255, 500)):
        for y0, y1 in zip((0, 40, 357, 365, 760), (40, 357, 365, 760)):
            repaint_draw_plane_area(
                pygame, partial, plane, font, 10, 20,
                PixelRect(x0, y0, x1, y1), layout=layout, control_font=font,
                appearance=PRINT_APPEARANCE,
            )
    assert pygame.image.tobytes(partial, "RGBA") == pygame.image.tobytes(full, "RGBA")
    # Crisp 2px ink right edge at x=248..249 and bottom edge at y=358..359.
    assert tuple(full.get_at((249, 100)))[:3] == PRINT_APPEARANCE.border
    assert tuple(full.get_at((100, 359)))[:3] == PRINT_APPEARANCE.border



