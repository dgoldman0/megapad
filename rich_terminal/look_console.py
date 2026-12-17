# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Host-only Console terminal look helpers and deterministic pane accents.

Implements the dark luminous panel aesthetic described in
``docs/rich-terminal/TERMINAL-LOOKS.md`` strictly on the host side.  No look
name, font, or colour crosses the retained wire; pane accents are assigned
deterministically by pane order and identity, never by reading app titles.
"""

from __future__ import annotations

import math
from collections import OrderedDict
from dataclasses import dataclass

from .appearance import Appearance, PaneAccent, paint_channel
from .retained_scene import ControlKind, ControlState, StatusSeverity
from .retained_view import (
    PaneDraw,
    RetainedDrawPlane,
    StatusFieldDraw,
    TaskBarDraw,
    TextGridDraw,
)
from .semantic_content import SemanticTextRole, SemanticTextState, TextStyle

_ATLAS_SCALE = 4
_ELBOW_CACHE_MAX_ENTRIES = 64
_ELBOW_CACHE: OrderedDict[tuple, object] = OrderedDict()

_DOT_CACHE_MAX_ENTRIES = 64
_DOT_CACHE: OrderedDict[tuple, object] = OrderedDict()


@dataclass(frozen=True, slots=True)
class PaneHeaderInfo:
    """Host-derived pane chrome context for one pane content region."""

    title: str
    focused: bool
    has_top_inset: bool
    has_left_rail: bool
    print_right_edge: bool = False
    print_bottom_edge: bool = False


@dataclass(frozen=True, slots=True)
class PaneAccentMap:
    """Deterministic per-pane and per-region accents and headers for one plane."""

    by_pane: dict[tuple[int, int, int, int], PaneAccent]
    by_region: dict[tuple[int, int, int], PaneAccent]
    pane_order: tuple[PaneAccent, ...]
    headers_by_region: dict[tuple[int, int, int], PaneHeaderInfo] = None  # type: ignore[assignment]
    taskbar_band: tuple[int, int] | None = None
    taskbar_connector_cols: tuple[int, int] | None = None

    def __post_init__(self) -> None:
        if self.headers_by_region is None:
            object.__setattr__(self, "headers_by_region", {})

    def for_pane(self, region, draw: PaneDraw, appearance: Appearance) -> PaneAccent:
        key = (region.owner_id, region.owner_generation, region.region_id, draw.object_id)
        found = self.by_pane.get(key)
        return found if found is not None else appearance.pane_accent(0)

    def for_region(self, region, appearance: Appearance) -> PaneAccent:
        key = (region.owner_id, region.owner_generation, region.region_id)
        found = self.by_region.get(key)
        return found if found is not None else appearance.pane_accent(0)

    def header_for_region(self, region) -> PaneHeaderInfo | None:
        key = (region.owner_id, region.owner_generation, region.region_id)
        return self.headers_by_region.get(key)

    def for_task(self, task_index: int, appearance: Appearance) -> PaneAccent:
        if 0 <= task_index < len(self.pane_order):
            return self.pane_order[task_index]
        return appearance.pane_accent(task_index)


_EMPTY_ACCENTS = PaneAccentMap({}, {}, (), {}, None, None)


def build_pane_accents(
    plane: RetainedDrawPlane | None,
    appearance: Appearance,
) -> PaneAccentMap:
    """Assign console hues strictly by pane order and capture pane headers/taskbar band."""
    if plane is None or not (appearance.is_console or appearance.is_print):
        return _EMPTY_ACCENTS
    by_pane: dict[tuple[int, int, int, int], PaneAccent] = {}
    by_region: dict[tuple[int, int, int], PaneAccent] = {}
    headers: dict[tuple[int, int, int], PaneHeaderInfo] = {}
    order: list[PaneAccent] = []
    taskbar_band: tuple[int, int] | None = None
    tb_right_col = 0
    tb_status_left: int | None = None
    chrome_cols = 0
    pane_entries: list[tuple[object, PaneDraw]] = []
    for region in plane.regions:
        for draw in region.draws:
            if isinstance(draw, TaskBarDraw):
                tb_row = region.logical_y + draw.bounds.cell_y
                if taskbar_band is None:
                    taskbar_band = (tb_row, draw.bounds.cell_rows)
                    chrome_cols = max(chrome_cols, region.logical_x + region.logical_cols)
                if tb_row == taskbar_band[0]:
                    tb_right_col = max(tb_right_col, region.logical_x + draw.bounds.cell_right)
            elif isinstance(draw, PaneDraw):
                chrome_cols = max(chrome_cols, region.logical_x + region.logical_cols)
                pane_entries.append((region, draw))
    if taskbar_band is not None:
        tb_row = taskbar_band[0]
        for region in plane.regions:
            for draw in region.draws:
                if (
                    isinstance(draw, StatusFieldDraw)
                    and region.logical_y + draw.bounds.cell_y == tb_row
                ):
                    sf_left = region.logical_x + draw.bounds.cell_x
                    if tb_status_left is None or sf_left < tb_status_left:
                        tb_status_left = sf_left
    tb_limit_row = taskbar_band[0] if taskbar_band is not None else 0
    pane_index = 0
    for region, draw in pane_entries:
        accent = appearance.pane_accent(pane_index)
        pane_index += 1
        order.append(accent)
        by_pane[(region.owner_id, region.owner_generation, region.region_id, draw.object_id)] = accent
        if draw.content_region_id > 0:
            rkey = (region.owner_id, region.owner_generation, draw.content_region_id)
            by_region[rkey] = accent
            outer_right = region.logical_x + draw.bounds.cell_right
            outer_bottom = region.logical_y + draw.bounds.cell_bottom
            content_flush_right = (
                draw.content_bounds.cell_x + draw.content_bounds.cell_cols
                == draw.bounds.cell_cols
            )
            content_flush_bottom = (
                draw.content_bounds.cell_y + draw.content_bounds.cell_rows
                == draw.bounds.cell_rows
            )
            headers[rkey] = PaneHeaderInfo(
                title=draw.title,
                focused=bool(draw.focused),
                has_top_inset=draw.content_bounds.cell_y > 0,
                has_left_rail=draw.content_bounds.cell_x >= 2,
                print_right_edge=(
                    appearance.is_print
                    and content_flush_right
                    and chrome_cols > 0
                    and outer_right < chrome_cols
                ),
                print_bottom_edge=(
                    appearance.is_print
                    and content_flush_bottom
                    and tb_limit_row > 0
                    and outer_bottom < tb_limit_row
                ),
            )
    connector_cols: tuple[int, int] | None = None
    if taskbar_band is not None and tb_right_col > 0:
        end_col = tb_status_left if tb_status_left is not None else chrome_cols
        if end_col > tb_right_col:
            connector_cols = (tb_right_col, end_col)
    return PaneAccentMap(
        by_pane, by_region, tuple(order), headers, taskbar_band, connector_cols
    )


def blend_rgb(
    foreground: tuple[int, int, int],
    background: tuple[int, int, int],
    alpha: float,
) -> tuple[int, int, int]:
    """Deterministically pre-blend RGB over an opaque background."""
    inv = 1.0 - alpha
    return (
        max(0, min(255, int(round(foreground[0] * alpha + background[0] * inv)))),
        max(0, min(255, int(round(foreground[1] * alpha + background[1] * inv)))),
        max(0, min(255, int(round(foreground[2] * alpha + background[2] * inv)))),
    )


def console_severity_color(
    severity: StatusSeverity,
    appearance: Appearance,
    pane_accent: PaneAccent,
) -> tuple[int, int, int]:
    if severity is StatusSeverity.INFO:
        return pane_accent.accent
    if severity is StatusSeverity.SUCCESS:
        return appearance.success
    if severity is StatusSeverity.WARNING:
        return appearance.warning
    if severity is StatusSeverity.ERROR:
        return appearance.error
    return appearance.text


def is_calendar_grid(draw: TextGridDraw) -> bool:
    """Structurally recognize a 7-column calendar grid without reading app names."""
    items = draw.content.items
    if not items:
        return False
    col_headers_by_row: dict[int, int] = {}
    day_like = 0
    total_content = 0
    for item in items:
        if item.role is SemanticTextRole.COLUMN_HEADER:
            col_headers_by_row[item.row] = col_headers_by_row.get(item.row, 0) + 1
        elif item.role is SemanticTextRole.CONTENT:
            total_content += 1
            stripped = item.text.strip()
            if stripped.isdigit() and 1 <= int(stripped) <= 31:
                day_like += 1
    has_seven_day_header = any(count == 7 for count in col_headers_by_row.values())
    return has_seven_day_header and total_content >= 20 and day_like * 4 >= total_content * 3


def _elbow_surface(
    pygame_module,
    radius: int,
    rail_w: int,
    bar_h: int,
    color: tuple[int, int, int],
    *,
    bottom: bool,
    glow: bool,
):
    """Return a bounded, 4x-supersampled tapered quarter-arc tile."""
    key = (id(pygame_module), radius, rail_w, bar_h, color, bottom, glow)
    cached = _ELBOW_CACHE.get(key)
    if cached is not None:
        _ELBOW_CACHE.move_to_end(key)
        return cached
    scale = _ATLAS_SCALE
    side = radius
    large_side = side * scale
    large = pygame_module.Surface((large_side, large_side), flags=pygame_module.SRCALPHA)
    r = float(large_side)
    rw = float(rail_w * scale)
    bh = float(bar_h * scale)
    steps = 48

    def arc_polygon(outer_pad: float, inner_pad: float) -> list[tuple[float, float]]:
        outer_rx = max(1.0, r - outer_pad)
        outer_ry = max(1.0, r - outer_pad)
        inner_rx = max(0.0, r - rw - inner_pad)
        inner_ry = max(0.0, r - bh - inner_pad)
        pts: list[tuple[float, float]] = []
        for i in range(steps + 1):
            angle = math.pi + (math.pi * 0.5) * (i / steps)
            pts.append((r + outer_rx * math.cos(angle), r + outer_ry * math.sin(angle)))
        for i in range(steps, -1, -1):
            angle = math.pi + (math.pi * 0.5) * (i / steps)
            pts.append((r + inner_rx * math.cos(angle), r + inner_ry * math.sin(angle)))
        return pts

    if glow:
        pygame_module.draw.polygon(large, (*color, 34), arc_polygon(0.0, 2.5 * scale))
        pygame_module.draw.polygon(large, (*color, 64), arc_polygon(0.0, 1.0 * scale))
    pygame_module.draw.polygon(large, (*color, 255), arc_polygon(0.0, 0.0))
    tile = pygame_module.transform.smoothscale(large, (side, side))
    if bottom:
        tile = pygame_module.transform.flip(tile, False, True)
    while len(_ELBOW_CACHE) >= _ELBOW_CACHE_MAX_ENTRIES:
        _ELBOW_CACHE.popitem(last=False)
    _ELBOW_CACHE[key] = tile
    return tile


def blit_clipped_tile(pygame_module, surface, tile, left: int, top: int, clip) -> None:
    """Blit TILE at (LEFT, TOP), cropped in Python to CLIP for partial-repaint parity."""
    tw, th = tile.get_size()
    x0 = max(left, clip.left)
    y0 = max(top, clip.top)
    x1 = min(left + tw, clip.right)
    y1 = min(top + th, clip.bottom)
    if x0 >= x1 or y0 >= y1:
        return
    src = pygame_module.Rect(x0 - left, y0 - top, x1 - x0, y1 - y0)
    surface.blit(tile.subsurface(src), (x0, y0))


def paint_dot(
    pygame_module,
    surface,
    cx: int,
    cy: int,
    diameter: int,
    color: tuple[int, int, int],
    clip,
    *,
    hollow: bool = False,
    glow: bool = False,
) -> None:
    """Paint one antialiased indicator dot strictly clipped to CLIP."""
    diameter = max(4, min(16, diameter))
    pad = 3 if glow else 1
    size = diameter + 2 * pad
    key = (id(pygame_module), diameter, color, hollow, glow)
    tile = _DOT_CACHE.get(key)
    if tile is None:
        scale = _ATLAS_SCALE
        large = pygame_module.Surface((size * scale, size * scale), flags=pygame_module.SRCALPHA)
        center = (size * scale // 2, size * scale // 2)
        rad = (diameter * scale) // 2
        if glow:
            pygame_module.draw.circle(large, (*color, 55), center, rad + 2 * scale)
            pygame_module.draw.circle(large, (*color, 95), center, rad + scale)
        if hollow:
            stroke = max(scale, int(round(1.5 * scale)))
            pygame_module.draw.circle(large, (*color, 255), center, rad, width=stroke)
        else:
            pygame_module.draw.circle(large, (*color, 255), center, rad)
        tile = pygame_module.transform.smoothscale(large, (size, size))
        while len(_DOT_CACHE) >= _DOT_CACHE_MAX_ENTRIES:
            _DOT_CACHE.popitem(last=False)
        _DOT_CACHE[key] = tile
    else:
        _DOT_CACHE.move_to_end(key)
    blit_clipped_tile(pygame_module, surface, tile, cx - size // 2, cy - size // 2, clip)


def paint_apps_icon(
    pygame_module,
    surface,
    left: int,
    center_y: int,
    size: int,
    color: tuple[int, int, int],
    clip,
) -> None:
    """Paint a crisp 2x2 four-square launcher mark strictly inside CLIP."""
    size = max(8, min(16, size))
    gap = max(2, size // 5)
    box = max(2, (size - gap) // 2)
    top = center_y - (2 * box + gap) // 2
    for row in range(2):
        for col in range(2):
            bx = left + col * (box + gap)
            by = top + row * (box + gap)
            x0, y0 = max(bx, clip.left), max(by, clip.top)
            x1, y1 = min(bx + box, clip.right), min(by + box, clip.bottom)
            if x0 < x1 and y0 < y1:
                rect = pygame_module.Rect(bx, by, box, box)
                prior = surface.get_clip()
                try:
                    surface.set_clip(clip)
                    pygame_module.draw.rect(surface, color, rect, width=1)
                finally:
                    surface.set_clip(prior)


def tracked_ascii_text(text: str) -> bool:
    """Return True when TEXT can safely receive uppercase inter-letter tracking."""
    return bool(text) and text.isascii()


def tracked_text_width(font, text: str, tracking: int, *, bold: bool = False) -> int:
    if not text:
        return 0
    styled = bold and callable(getattr(font, "set_bold", None))
    prior_bold = font.get_bold() if styled else False
    if styled:
        font.set_bold(True)
    try:
        if not tracked_ascii_text(text) or tracking <= 0:
            return font.size(text)[0]
        upper = text.upper()
        total = sum(font.size(ch)[0] for ch in upper)
        return total + tracking * max(0, len(upper) - 1)
    finally:
        if styled:
            font.set_bold(prior_bold)


def paint_tracked_text(
    pygame_module,
    surface,
    font,
    text: str,
    color: tuple[int, int, int],
    *,
    left: int,
    right: int,
    center_y: int,
    clip,
    tracking: int = 2,
    uppercase: bool = True,
    bold: bool = False,
) -> int:
    """Paint spaced uppercase ASCII text cleanly inside [LEFT, RIGHT) and CLIP."""
    if not text or left >= right or clip.width <= 0 or clip.height <= 0:
        return left
    display = text.upper() if uppercase and tracked_ascii_text(text) else text
    styled = bold and callable(getattr(font, "set_bold", None))
    prior_bold = font.get_bold() if styled else False
    if styled:
        font.set_bold(True)
    prior_clip = surface.get_clip()
    try:
        effective = clip.clip(pygame_module.Rect(left, clip.top, max(0, right - left), clip.height))
        if effective.width <= 0 or effective.height <= 0:
            return left
        surface.set_clip(effective)
        if not tracked_ascii_text(display) or tracking <= 0:
            rendered = font.render(display, True, color)
            top = center_y - rendered.get_height() // 2
            surface.blit(rendered, (left, top))
            return left + rendered.get_width()
        x = left
        for ch in display:
            if x >= right:
                break
            glyph = font.render(ch, True, color)
            top = center_y - glyph.get_height() // 2
            surface.blit(glyph, (x, top))
            x += glyph.get_width() + tracking
        return max(left, x - tracking)
    finally:
        surface.set_clip(prior_clip)
        if styled:
            font.set_bold(prior_bold)


def paint_console_pane(
    pygame_module,
    surface,
    font,
    outer,
    content,
    bands,
    clip,
    draw: PaneDraw,
    cell_w: int,
    cell_h: int,
    appearance: Appearance,
    pane_accent: PaneAccent,
    *,
    wide_rect_cls,
    bounded_rect_fn,
    clipped_rect_fn,
) -> None:
    """Paint the Console curved L-rail frame strictly inside outer minus content."""
    left_w = content.left - outer.left
    top_h = content.top - outer.top
    bottom_h = outer.bottom - content.bottom
    right_w = outer.right - content.right
    accent = pane_accent.accent
    bright = pane_accent.bright
    mid = pane_accent.mid
    focused = bool(draw.focused)

    has_console_rail = left_w >= 8
    rail_inset = 2 if left_w >= 20 else 0
    rail_x = outer.left + rail_inset
    rail_w = max(5, min(8, (left_w - rail_inset) // 3))
    bar_h = 2
    cap_h = 8 if top_h == 0 else min(8, max(5, top_h // 2))
    cap_w = min(64, max(32, outer.width // 7))
    cap_top = outer.top + 1 if top_h == 0 else outer.top
    bar_y = cap_top + max(1, (cap_h - bar_h) // 2)

    # Choose the elbow radius so the inner curve stays completely clear of content.
    # When top_h == 0 (integrated header in row 0), radius == left_w - rail_inset
    # seats the quarter-arc cleanly inside the left rail band so its top meets
    # MenuBarDraw seamlessly at (content.left, bar_y).
    max_r = min(44, max(12, min(outer.width // 3, outer.height // 3)))
    if has_console_rail:
        if top_h == 0:
            radius = max(12, min(max_r, left_w - rail_inset))
        else:
            radius = max(12, min(max_r, left_w - rail_inset + top_h - max(rail_w, bar_h) - 2))
    else:
        radius = 0

    # Vertical split points along the left rail for the segmented Console look.
    # Per console-desk.html, short tiled panes end cleanly in the segmented rail
    # + accent dot; only tall full-height panes add the bottom-left elbow curve.
    has_bottom_curve = (
        has_console_rail
        and bottom_h >= 6
        and outer.height >= max(28 * cell_h, 540)
    )
    bottom_r = (
        min(radius, max(12, left_w - rail_inset + bottom_h - max(rail_w, bar_h) - 2))
        if has_bottom_curve
        else 0
    )
    rail_top_frac = 0.36 if has_bottom_curve else 0.48
    rail_top_end = outer.top + min(
        max(radius + 24, int(outer.height * rail_top_frac)),
        outer.height - (bottom_r + 64 if has_bottom_curve else 64),
    )
    seg_gap = max(8, min(12, cell_h // 2))
    dot_size = rail_w

    # Compute lower segments on the left rail.
    segments: list[tuple[int, int, tuple[int, int, int]]] = []
    if has_console_rail:
        avail_bottom = (
            outer.bottom - 2 - bottom_r - seg_gap
            if has_bottom_curve
            else outer.bottom - max(8, bottom_h)
        )
        cur = rail_top_end + seg_gap
        rem = avail_bottom - cur
        if rem >= dot_size + 24:
            # Main mid-tone segment, bright short segment, and accent dot.
            seg1_h = max(14, int((rem - dot_size - 2 * seg_gap) * 0.72))
            seg2_h = max(10, rem - seg1_h - dot_size - 2 * seg_gap)
            if seg1_h > 0:
                segments.append((cur, seg1_h, mid))
                cur += seg1_h + seg_gap
            if seg2_h > 0 and cur + seg2_h + seg_gap + dot_size <= avail_bottom + 2:
                segments.append((cur, seg2_h, bright))
                cur += seg2_h + seg_gap
            if cur + dot_size <= avail_bottom + 2:
                segments.append((cur, dot_size, accent))
        elif rem >= dot_size:
            segments.append((cur, dot_size, mid))

    top_elbow = (
        _elbow_surface(pygame_module, radius, rail_w, bar_h, accent, bottom=False, glow=True)
        if has_console_rail
        else None
    )
    bottom_elbow = (
        _elbow_surface(pygame_module, bottom_r, rail_w, bar_h, accent, bottom=True, glow=True)
        if has_bottom_curve
        else None
    )

    for band in bands:
        visible = bounded_rect_fn(pygame_module, band, clip)
        if visible.width <= 0 or visible.height <= 0:
            continue
        surface.set_clip(visible)
        surface.fill(appearance.surface, visible)
        if not has_console_rail:
            # Compact/fallback pane divider when insets are 0..1 cells.
            line_color = accent if focused else mid
            if right_w > 0 and band.left == content.right:
                cx = band.left + band.width // 2
                line = clipped_rect_fn(pygame_module, cx, band.top, cx + 1, band.bottom, visible)
                if line is not None:
                    surface.fill(line_color, line)
            elif bottom_h > 0 and band.top == content.bottom:
                cy = band.top + band.height // 2
                line = clipped_rect_fn(pygame_module, band.left, cy, band.right, cy + 1, visible)
                if line is not None:
                    surface.fill(line_color, line)
            continue

        # 1. Top-left curved elbow (straddles top band and left band).
        if top_elbow is not None:
            blit_clipped_tile(pygame_module, surface, top_elbow, rail_x, bar_y, visible)

        # 2. Horizontal 2px top bar + soft luminous halo extending from elbow to end cap.
        top_line_left = rail_x + radius
        top_line_right = outer.right - max(0, cap_w // 2)
        if top_line_right > top_line_left:
            glow_line = clipped_rect_fn(
                pygame_module,
                top_line_left,
                bar_y + bar_h,
                top_line_right,
                bar_y + bar_h + 2,
                visible,
            )
            if glow_line is not None:
                surface.fill(blend_rgb(accent, appearance.surface, 0.18), glow_line)
            top_line = clipped_rect_fn(
                pygame_module, top_line_left, bar_y, top_line_right, bar_y + bar_h, visible
            )
            if top_line is not None:
                surface.fill(accent, top_line)

        # 3. Top-right rounded end cap pill centered on the 2px top rail.
        cap_rect = wide_rect_cls(
            max(rail_x + radius, outer.right - cap_w),
            cap_top,
            min(cap_w, max(0, outer.right - (rail_x + radius))),
            cap_h,
        )
        if cap_rect.width >= 6 and cap_rect.height >= 4:
            paint_channel(
                pygame_module, surface, cap_rect, accent, radius=cap_rect.height // 2
            )

        # 4. Vertical main upper rail seamlessly continuing below the top elbow.
        rail_y0 = bar_y + radius
        rail_y1 = max(rail_y0, rail_top_end)
        if rail_y1 > rail_y0:
            glow_alpha = 0.20 if focused else 0.12
            glow_rect = clipped_rect_fn(
                pygame_module,
                rail_x + rail_w,
                rail_y0,
                rail_x + rail_w + 3,
                rail_y1,
                visible,
            )
            if glow_rect is not None:
                surface.fill(blend_rgb(accent, appearance.surface, glow_alpha), glow_rect)
            cap_r = min(rail_w // 2, max(0, (rail_y1 - rail_y0) // 2))
            shaft = clipped_rect_fn(
                pygame_module, rail_x, rail_y0, rail_x + rail_w, rail_y1 - cap_r, visible
            )
            if shaft is not None:
                surface.fill(accent, shaft)
            if cap_r >= 2:
                paint_dot(
                    pygame_module,
                    surface,
                    rail_x + rail_w // 2,
                    rail_y1 - cap_r,
                    rail_w,
                    accent,
                    visible,
                )

        # 5. Segmented lower left rail (mid segment, bright segment, accent dot).
        for seg_y, seg_h, seg_color in segments:
            seg_rect = wide_rect_cls(rail_x, seg_y, rail_w, seg_h)
            if seg_h <= rail_w + 1:
                paint_dot(
                    pygame_module,
                    surface,
                    rail_x + rail_w // 2,
                    seg_y + seg_h // 2,
                    rail_w,
                    seg_color,
                    visible,
                )
            else:
                paint_channel(
                    pygame_module, surface, seg_rect, seg_color, radius=min(rail_w // 2, 4)
                )

        # 6. Bottom-left curved elbow + bottom accent tail on tall panes.
        if bottom_elbow is not None:
            b_top = outer.bottom - 2 - bottom_r
            blit_clipped_tile(pygame_module, surface, bottom_elbow, rail_x, b_top, visible)
            tail_w = min(outer.width - bottom_r - 12, max(64, outer.width // 4))
            if tail_w > 0:
                b_line = clipped_rect_fn(
                    pygame_module,
                    rail_x + bottom_r,
                    outer.bottom - 2 - bar_h,
                    rail_x + bottom_r + tail_w,
                    outer.bottom - 2,
                    visible,
                )
                if b_line is not None:
                    surface.fill(accent, b_line)
                rule_left = rail_x + bottom_r + tail_w + 12
                if rule_left < outer.right:
                    tail_rule = clipped_rect_fn(
                        pygame_module,
                        rule_left,
                        outer.bottom - 2 - bar_h,
                        outer.right,
                        outer.bottom - 2,
                        visible,
                    )
                    if tail_rule is not None:
                        surface.fill(appearance.rule, tail_rule)

    # 7. Tracked uppercase pane title cleanly seated in the reserved top header band.
    if draw.title and top_h >= max(10, cell_h // 2) and outer.width >= 6 * cell_w:
        title_left = max(outer.left + (left_w if left_w > 0 else cell_w), rail_x + radius // 2 + 12)
        title_right = outer.right - (cap_w + 12 if has_console_rail else cell_w)
        if title_right > title_left + 12:
            title_top = bar_y + bar_h + 1 if has_console_rail else outer.top
            title_bottom = content.top
            title_band = wide_rect_cls(
                title_left, title_top, title_right - title_left, max(1, title_bottom - title_top)
            )
            visible_title = bounded_rect_fn(pygame_module, title_band, clip)
            if visible_title.width > 0 and visible_title.height > 0:
                paint_tracked_text(
                    pygame_module,
                    surface,
                    font,
                    draw.title,
                    accent,
                    left=title_left,
                    right=title_right,
                    center_y=(title_top + title_bottom) // 2,
                    clip=visible_title,
                    tracking=max(2, cell_w // 3),
                    uppercase=True,
                )


def console_text_theme(
    appearance: Appearance,
    pane_accent: PaneAccent,
    text_look_cls,
) -> dict[TextStyle, object]:
    """Return a Console syntax-highlighting map harmonized to PANE_ACCENT."""
    return {
        TextStyle.KEYWORD: text_look_cls(pane_accent.accent, bold=True),
        TextStyle.COMMENT: text_look_cls(appearance.muted_text, italic=True),
        TextStyle.STRING: text_look_cls(appearance.success),
        TextStyle.NUMBER: text_look_cls((168, 162, 245)),
        TextStyle.HEADING: text_look_cls(pane_accent.bright, bold=True),
        TextStyle.EMPHASIS: text_look_cls(appearance.text, italic=True),
        TextStyle.STRONG: text_look_cls((245, 249, 255), bold=True),
        TextStyle.CODE: text_look_cls(pane_accent.bright),
        TextStyle.LINK: text_look_cls(appearance.warning, underline=appearance.warning),
        TextStyle.ERROR: text_look_cls(appearance.error, underline=appearance.error),
    }


def console_grid_role_color(
    role: SemanticTextRole,
    appearance: Appearance,
    pane_accent: PaneAccent,
) -> tuple[int, int, int]:
    if role is SemanticTextRole.NUMBER:
        return pane_accent.accent
    if role is SemanticTextRole.FORMULA:
        return appearance.success
    if role is SemanticTextRole.ERROR:
        return appearance.error
    if role in (SemanticTextRole.ROW_HEADER, SemanticTextRole.COLUMN_HEADER):
        return appearance.muted_text
    return appearance.text


def console_task_is_launcher(kind: ControlKind) -> bool:
    return kind is ControlKind.LAUNCHER


def clean_taskbar_label(label: str, kind: ControlKind, state: ControlState) -> str:
    """Strip pure ASCII CELL frame delimiters ([1:Name*], [Name], <Name>) for Console/Print."""
    text = label.strip()
    if len(text) >= 2 and (
        (text[0] == "[" and text[-1] == "]")
        or (text[0] == "<" and text[-1] == ">")
        or (text[0] == "(" and text[-1] == ")")
        or (text[0] == "!" and text[-1] == "!")
    ):
        inner = text[1:-1]
        if kind is ControlKind.TASK:
            colon = inner.find(":")
            if colon > 0 and inner[:colon].isdigit():
                inner = inner[colon + 1:]
            if inner.endswith("*") and (state & ControlState.SELECTED):
                inner = inner[:-1]
            elif inner.endswith("~") and (state & ControlState.MINIMIZED):
                inner = inner[:-1]
        if inner.strip():
            return inner.strip()
    return label


def console_item_dot_color(
    primary_text: str,
    secondary_texts: tuple[str, ...],
    *,
    expandable: bool,
    selected: bool,
    current: bool,
    enabled: bool,
    unavailable: bool,
    appearance: Appearance,
    pane_accent: PaneAccent,
) -> tuple[int, int, int]:
    """Choose a subtle file/item dot hue for Console lists without reading app names."""
    if not enabled or unavailable:
        return appearance.disabled_text
    if selected or current:
        return pane_accent.accent
    if expandable or any(t.strip().lower() in ("dir", "folder") for t in secondary_texts):
        return pane_accent.accent
    lower = primary_text.strip().lower()
    if lower.endswith((".f", ".fs", ".4th", ".py", ".c", ".h")):
        return appearance.info
    if lower.endswith((".csv", ".tsv", ".json", ".toml")):
        return appearance.success
    if lower.endswith((".qoi", ".png", ".jpg", ".jpeg", ".pdf", ".svg")):
        return (168, 162, 245)
    return appearance.text


def console_item_row_height(content, total_rows: int, has_header: bool, appearance: Appearance) -> int:
    """Return negotiated list_row_height when rows fit its stride (matching list.f), else 1."""
    desired = appearance.layout_metrics.list_row_height
    if desired <= 1:
        return 1
    body_rows = max(1, total_rows - (1 if has_header else 0))
    stride = min(desired, body_rows)
    if stride <= 1:
        return 1
    count = content.viewport_count if content.viewport_count > 0 else len(content.shown_items())
    if count <= 0:
        return stride
    if (count - 1) * stride < body_rows:
        return stride
    return 1


def paint_chevron(
    pygame_module,
    surface,
    cx: int,
    cy: int,
    size: int,
    expanded: bool,
    color: tuple[int, int, int],
    clip,
) -> None:
    """Paint a crisp vector disclosure chevron (> or v) inside CLIP."""
    if clip.width <= 0 or clip.height <= 0 or size < 4:
        return
    half = max(2, size // 2)
    quarter = max(1, half // 2)
    if expanded:
        pts = [(cx - half, cy - quarter), (cx, cy + quarter + 1), (cx + half, cy - quarter)]
    else:
        pts = [(cx - quarter, cy - half), (cx + quarter + 1, cy), (cx - quarter, cy + half)]
    prior = surface.get_clip()
    try:
        surface.set_clip(clip)
        pygame_module.draw.lines(surface, color, False, pts, max(1, min(2, size // 5)))
    finally:
        surface.set_clip(prior)


__all__ = [
    "PaneAccentMap",
    "PaneHeaderInfo",
    "blend_rgb",
    "blit_clipped_tile",
    "build_pane_accents",
    "clean_taskbar_label",
    "console_grid_role_color",
    "console_item_dot_color",
    "console_item_row_height",
    "console_severity_color",
    "console_task_is_launcher",
    "console_text_theme",
    "is_calendar_grid",
    "paint_apps_icon",
    "paint_chevron",
    "paint_console_pane",
    "paint_dot",
    "paint_tracked_text",
    "tracked_ascii_text",
    "tracked_text_width",
]
