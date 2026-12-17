# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Host-only Print (paper-and-ink) terminal look helpers.

Implements the light e-paper aesthetic described in
``docs/rich-terminal/TERMINAL-LOOKS.md`` strictly on the host side: paper
(#E7E7E2), near-black ink (#191919), muted ink (#55554F), secondary hairline
rules (#A9A9A2), one selection/link blue (#23538F), and one today/warning
orange (#B4571E), with zero shadows, gradients, or glows.
"""

from __future__ import annotations

from .appearance import Appearance
from .look_console import blend_rgb
from .retained_scene import StatusSeverity
from .retained_view import PaneDraw
from .semantic_content import SemanticTextRole, TextStyle


def print_severity_color(severity: StatusSeverity, appearance: Appearance) -> tuple[int, int, int]:
    if severity in (StatusSeverity.WARNING, StatusSeverity.ERROR):
        return appearance.warning
    if severity in (StatusSeverity.INFO, StatusSeverity.SUCCESS):
        return appearance.accent
    return appearance.text


def print_text_theme(appearance: Appearance, text_look_cls) -> dict[TextStyle, object]:
    """Return a high-contrast paper-and-ink syntax theme."""
    return {
        TextStyle.KEYWORD: text_look_cls(appearance.text, bold=True),
        TextStyle.COMMENT: text_look_cls(appearance.muted_text, italic=True),
        TextStyle.STRING: text_look_cls(appearance.accent),
        TextStyle.NUMBER: text_look_cls(appearance.text),
        TextStyle.HEADING: text_look_cls(appearance.text, bold=True),
        TextStyle.EMPHASIS: text_look_cls(appearance.text, italic=True),
        TextStyle.STRONG: text_look_cls(appearance.text, bold=True),
        TextStyle.CODE: text_look_cls(appearance.text),
        TextStyle.LINK: text_look_cls(appearance.accent, underline=appearance.accent),
        TextStyle.ERROR: text_look_cls(appearance.error, underline=appearance.error),
    }


def print_grid_role_color(role: SemanticTextRole, appearance: Appearance) -> tuple[int, int, int]:
    if role is SemanticTextRole.ERROR:
        return appearance.error
    if role is SemanticTextRole.FORMULA:
        return appearance.accent
    if role in (SemanticTextRole.ROW_HEADER, SemanticTextRole.COLUMN_HEADER):
        return appearance.muted_text
    return appearance.text


def print_selection_tint(appearance: Appearance) -> tuple[int, int, int]:
    """Soft blue paper tint so ink text remains crisp under text-area selection."""
    return blend_rgb(appearance.selection, appearance.surface, 0.24)


def paint_print_pane(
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
    *,
    wide_rect_cls,
    bounded_rect_fn,
    clipped_rect_fn,
    paint_bounded_text_fn,
    bounded_text_width_fn,
) -> None:
    """Paint crisp ink pane rules and solid ink title blocks strictly outside content."""
    top_h = content.top - outer.top
    bottom_h = outer.bottom - content.bottom
    right_w = outer.right - content.right
    ink = appearance.border
    paper = appearance.surface
    tab_advance = max(1, cell_w * 4)

    for band in bands:
        visible = bounded_rect_fn(pygame_module, band, clip)
        if visible.width <= 0 or visible.height <= 0:
            continue
        surface.set_clip(visible)
        surface.fill(paper, visible)

        # Top header band: solid ink title block on the left + 2px ink bottom rule.
        if top_h > 0 and band.top == outer.top and band.bottom == content.top:
            rule_h = 2 if top_h >= 6 else 1
            rule = clipped_rect_fn(
                pygame_module, outer.left, content.top - rule_h, outer.right, content.top, visible
            )
            if rule is not None:
                surface.fill(ink, rule)

            if draw.title and top_h >= 8 and outer.width >= 4 * cell_w:
                pad_x = max(8, cell_w)
                max_lbl = max(1, outer.width - 2 * pad_x - 8)
                styled = callable(getattr(font, "set_bold", None))
                prior_bold = font.get_bold() if styled else False
                if styled:
                    font.set_bold(True)
                try:
                    lbl_w = bounded_text_width_fn(font, draw.title, max_lbl, tab_advance)
                    block_w = min(outer.width, lbl_w + 2 * pad_x)
                    block_rect = clipped_rect_fn(
                        pygame_module,
                        outer.left,
                        outer.top,
                        outer.left + block_w,
                        content.top - rule_h,
                        visible,
                    )
                    if block_rect is not None:
                        surface.fill(ink, block_rect)
                    title_box = wide_rect_cls(
                        outer.left + pad_x,
                        outer.top,
                        max(1, block_w - 2 * pad_x),
                        max(1, top_h - rule_h),
                    )
                    title_clip = bounded_rect_fn(pygame_module, title_box, visible)
                    if title_clip.width > 0 and title_clip.height > 0:
                        paint_bounded_text_fn(
                            pygame_module,
                            surface,
                            font,
                            draw.title,
                            paper,
                            title_clip,
                            left=title_box.left,
                            right=title_box.right,
                            top=title_box.top,
                            bottom=title_box.bottom,
                            tab_advance=tab_advance,
                        )
                finally:
                    if styled:
                        font.set_bold(prior_bold)

        # Right divider band: crisp 2px ink rule flush at the pane's right edge
        # so the adjacent pane's title block sits directly against it with zero gutter.
        if right_w > 0 and band.left == content.right:
            rule_w = 2 if right_w >= 4 else 1
            cx = outer.right - rule_w
            line = clipped_rect_fn(
                pygame_module, cx, band.top, cx + rule_w, band.bottom, visible
            )
            if line is not None:
                surface.fill(ink, line)

        # Bottom divider band: crisp 2px ink rule flush at the pane's bottom edge
        # so the next pane row starts directly below it with zero dead strip.
        if bottom_h > 0 and band.top == content.bottom:
            rule_h = 2 if bottom_h >= 4 else 1
            cy = outer.bottom - rule_h
            line = clipped_rect_fn(
                pygame_module, band.left, cy, band.right, cy + rule_h, visible
            )
            if line is not None:
                surface.fill(ink, line)


def paint_folder_icon(
    pygame_module,
    surface,
    left: int,
    cy: int,
    size: int,
    color: tuple[int, int, int],
    clip,
) -> None:
    """Paint a crisp outline folder icon matching print-desk.html."""
    if clip.width <= 0 or clip.height <= 0 or size < 8:
        return
    w = size
    h = max(6, int(round(size * 0.78)))
    top = cy - h // 2
    tab_w = max(4, w * 2 // 5)
    tab_h = max(2, h // 4)
    pts = [
        (left, top),
        (left + tab_w, top),
        (left + tab_w + tab_h, top + tab_h),
        (left + w - 1, top + tab_h),
        (left + w - 1, top + h - 1),
        (left, top + h - 1),
    ]
    prior = surface.get_clip()
    try:
        surface.set_clip(clip)
        pygame_module.draw.polygon(surface, color, pts, width=max(1, min(2, size // 9)))
    finally:
        surface.set_clip(prior)


def paint_file_icon(
    pygame_module,
    surface,
    left: int,
    cy: int,
    size: int,
    color: tuple[int, int, int],
    clip,
) -> None:
    """Paint a crisp folded-corner outline document icon matching print-desk.html."""
    if clip.width <= 0 or clip.height <= 0 or size < 8:
        return
    h = size
    w = max(6, int(round(size * 0.78)))
    x0 = left + (size - w) // 2
    y0 = cy - h // 2
    fold = max(3, w // 3)
    x1 = x0 + w - 1
    y1 = y0 + h - 1
    stroke = max(1, min(2, size // 9))
    outline = [
        (x0, y0),
        (x1 - fold, y0),
        (x1, y0 + fold),
        (x1, y1),
        (x0, y1),
    ]
    crease = [(x1 - fold, y0), (x1 - fold, y0 + fold), (x1, y0 + fold)]
    prior = surface.get_clip()
    try:
        surface.set_clip(clip)
        pygame_module.draw.polygon(surface, color, outline, width=stroke)
        pygame_module.draw.lines(surface, color, False, crease, stroke)
    finally:
        surface.set_clip(prior)


def paint_print_edge_borders(
    pygame_module,
    surface,
    region_rect,
    clip,
    appearance: Appearance,
    *,
    right_edge: bool,
    bottom_edge: bool,
    clipped_rect_fn,
) -> None:
    """Paint crisp 2px ink edge borders on zero-gap Print panes, clipped to CLIP."""
    if not (right_edge or bottom_edge) or clip.width <= 0 or clip.height <= 0:
        return
    ink = appearance.border
    rule = 2
    if right_edge:
        r_rect = clipped_rect_fn(
            pygame_module,
            region_rect.right - rule,
            region_rect.top,
            region_rect.right,
            region_rect.bottom,
            clip,
        )
        if r_rect is not None:
            surface.fill(ink, r_rect)
    if bottom_edge:
        b_rect = clipped_rect_fn(
            pygame_module,
            region_rect.left,
            region_rect.bottom - rule,
            region_rect.right,
            region_rect.bottom,
            clip,
        )
        if b_rect is not None:
            surface.fill(ink, b_rect)


__all__ = [
    "paint_file_icon",
    "paint_folder_icon",
    "paint_print_edge_borders",
    "paint_print_pane",
    "print_grid_role_color",
    "print_selection_tint",
    "print_severity_color",
    "print_text_theme",
]
