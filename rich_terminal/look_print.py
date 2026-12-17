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
                    if draw.focused:
                        focus_bar = clipped_rect_fn(
                            pygame_module,
                            outer.left,
                            outer.top,
                            outer.left + min(4, max(2, block_w)),
                            content.top - rule_h,
                            visible,
                        )
                        if focus_bar is not None:
                            surface.fill(appearance.accent, focus_bar)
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

        # Right divider band: crisp 2px ink rule separating adjacent pane columns.
        if right_w > 0 and band.left == content.right:
            rule_w = 2 if right_w >= 4 else 1
            cx = band.left + (band.width - rule_w) // 2
            line = clipped_rect_fn(
                pygame_module, cx, band.top, cx + rule_w, band.bottom, visible
            )
            if line is not None:
                surface.fill(ink, line)

        # Bottom divider band: crisp 2px ink rule separating adjacent pane rows.
        if bottom_h > 0 and band.top == content.bottom:
            rule_h = 2 if bottom_h >= 4 else 1
            cy = band.top + (band.height - rule_h) // 2
            line = clipped_rect_fn(
                pygame_module, band.left, cy, band.right, cy + rule_h, visible
            )
            if line is not None:
                surface.fill(ink, line)


__all__ = [
    "paint_print_pane",
    "print_grid_role_color",
    "print_selection_tint",
    "print_severity_color",
    "print_text_theme",
]
