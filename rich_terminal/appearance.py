# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Host-owned appearances and bounded, antialiased channel materials.

An appearance never enters the retained protocol.  The small nine-patch
atlases below cache curved edges, not window-sized surfaces: their allocation
is independent of guest coordinates, pane size, and the number of frames.
"""

from __future__ import annotations

from collections import OrderedDict
from dataclasses import dataclass

from .retained_wire import DEFAULT_LAYOUT_METRICS, LayoutMetrics

_VALID_LOOKS = frozenset({"reference", "flowing", "console", "print"})


def _check_rgb(value, field_name: str) -> None:
    if not isinstance(value, tuple) or len(value) != 3 or any(
        type(channel) is not int or not 0 <= channel <= 255 for channel in value
    ):
        raise ValueError(f"{field_name} must be an immutable RGB tuple")


@dataclass(frozen=True, slots=True)
class PaneAccent:
    """One deterministic console-look accent triad (primary, bright, mid)."""

    accent: tuple[int, int, int]
    bright: tuple[int, int, int]
    mid: tuple[int, int, int]

    def __post_init__(self) -> None:
        _check_rgb(self.accent, "accent")
        _check_rgb(self.bright, "bright")
        _check_rgb(self.mid, "mid")


# Fixed deterministic pane hues for the console look (assigned strictly by pane
# order/identity, never by reading application names or titles).
CONSOLE_PANE_ACCENTS: tuple[PaneAccent, ...] = (
    PaneAccent((106, 219, 234), (180, 238, 245), (46, 143, 163)),   # Cyan
    PaneAccent((245, 185, 99), (250, 217, 166), (185, 123, 44)),    # Amber
    PaneAccent((168, 162, 245), (208, 204, 251), (110, 103, 201)),  # Violet
    PaneAccent((242, 141, 122), (250, 194, 183), (181, 88, 72)),    # Coral
    PaneAccent((127, 217, 172), (188, 236, 212), (60, 150, 107)),   # Mint
)

CONSOLE_LAYOUT_METRICS = LayoutMetrics(
    min_control_rows=2,
    list_row_height=2,
    pane_inset_left=3,
    pane_inset_top=0,
    pane_inset_right=0,
    pane_inset_bottom=1,
    pane_gap_cols=3,
    pane_gap_rows=2,
)

PRINT_LAYOUT_METRICS = LayoutMetrics(
    min_control_rows=2,
    list_row_height=2,
    pane_inset_left=0,
    pane_inset_top=0,
    pane_inset_right=0,
    pane_inset_bottom=0,
    pane_gap_cols=0,
    pane_gap_rows=0,
)


@dataclass(frozen=True, slots=True)
class Appearance:
    name: str
    flowing: bool = False
    surface: tuple[int, int, int] = (18, 23, 31)
    channel: tuple[int, int, int] = (23, 32, 38)
    border: tuple[int, int, int] = (74, 94, 103)
    highlight: tuple[int, int, int] = (114, 140, 148)
    accent: tuple[int, int, int] = (132, 246, 218)
    selection: tuple[int, int, int] = (35, 62, 65)
    layout_metrics: LayoutMetrics = DEFAULT_LAYOUT_METRICS
    look: str = "reference"
    text: tuple[int, int, int] = (239, 243, 249)
    secondary_text: tuple[int, int, int] = (186, 197, 212)
    muted_text: tuple[int, int, int] = (157, 168, 184)
    disabled_text: tuple[int, int, int] = (103, 113, 128)
    rule: tuple[int, int, int] = (72, 84, 102)
    popup_surface: tuple[int, int, int] = (27, 33, 43)
    warning: tuple[int, int, int] = (248, 202, 126)
    error: tuple[int, int, int] = (250, 145, 146)
    success: tuple[int, int, int] = (132, 246, 218)
    info: tuple[int, int, int] = (143, 199, 245)
    pane_accents: tuple[PaneAccent, ...] = ()

    def __post_init__(self):
        if not isinstance(self.name, str) or not self.name:
            raise ValueError("appearance name must be nonempty text")
        if not isinstance(self.flowing, bool):
            raise TypeError("flowing must be bool")
        if self.look not in _VALID_LOOKS:
            raise ValueError(f"unknown appearance look {self.look!r}")
        for field_name in (
            "surface", "channel", "border", "highlight", "accent", "selection",
            "text", "secondary_text", "muted_text", "disabled_text", "rule",
            "popup_surface", "warning", "error", "success", "info",
        ):
            _check_rgb(getattr(self, field_name), field_name)
        if not isinstance(self.pane_accents, tuple) or any(
            not isinstance(item, PaneAccent) for item in self.pane_accents
        ):
            raise TypeError("pane_accents must be a tuple of PaneAccent")
        if not isinstance(self.layout_metrics, LayoutMetrics):
            raise TypeError("layout_metrics must be LayoutMetrics")

    @property
    def is_console(self) -> bool:
        return self.look == "console"

    @property
    def is_print(self) -> bool:
        return self.look == "print"

    @property
    def is_light(self) -> bool:
        return self.look == "print"

    def pane_accent(self, index: int) -> PaneAccent:
        if self.pane_accents:
            return self.pane_accents[index % len(self.pane_accents)]
        return PaneAccent(self.accent, self.highlight, self.border)


# Give menus, actions and fields two cells of height while retaining the
# denser one-line lists. A peer without layout support can still send one.
COMPACT_LAYOUT_METRICS = LayoutMetrics(min_control_rows=2)
REFERENCE_APPEARANCE = Appearance(
    "reference", look="reference", layout_metrics=COMPACT_LAYOUT_METRICS,
)
FLOWING_APPEARANCE = Appearance(
    "flowing", flowing=True, surface=(12, 20, 25), look="flowing",
    layout_metrics=LayoutMetrics(min_control_rows=2, list_row_height=2),
)
CONSOLE_APPEARANCE = Appearance(
    "console",
    flowing=False,
    look="console",
    surface=(6, 9, 15),
    channel=(12, 18, 27),
    border=(43, 55, 70),
    highlight=(180, 238, 245),
    accent=(106, 219, 234),
    selection=(20, 39, 46),
    text=(220, 229, 239),
    secondary_text=(174, 187, 203),
    muted_text=(132, 145, 163),
    disabled_text=(75, 86, 102),
    rule=(24, 33, 45),
    popup_surface=(12, 18, 27),
    warning=(245, 185, 99),
    error=(242, 141, 122),
    success=(127, 217, 172),
    info=(106, 219, 234),
    pane_accents=CONSOLE_PANE_ACCENTS,
    layout_metrics=CONSOLE_LAYOUT_METRICS,
)
PRINT_APPEARANCE = Appearance(
    "print",
    flowing=False,
    look="print",
    surface=(231, 231, 226),
    channel=(222, 222, 216),
    border=(25, 25, 25),
    highlight=(25, 25, 25),
    accent=(35, 83, 143),
    selection=(35, 83, 143),
    text=(25, 25, 25),
    secondary_text=(25, 25, 25),
    muted_text=(85, 85, 79),
    disabled_text=(132, 132, 126),
    rule=(169, 169, 162),
    popup_surface=(231, 231, 226),
    warning=(180, 87, 30),
    error=(180, 87, 30),
    success=(35, 83, 143),
    info=(35, 83, 143),
    pane_accents=(),
    layout_metrics=PRINT_LAYOUT_METRICS,
)

APPEARANCE_NAMES: tuple[str, ...] = ("reference", "flowing", "console", "print")
_APPEARANCES: dict[str, Appearance] = {
    "reference": REFERENCE_APPEARANCE,
    "flowing": FLOWING_APPEARANCE,
    "console": CONSOLE_APPEARANCE,
    "print": PRINT_APPEARANCE,
}


def get_appearance(name: str) -> Appearance:
    """Resolve a viewer option without mutating a process-wide theme."""
    resolved = _APPEARANCES.get(name)
    if resolved is not None:
        return resolved
    raise ValueError(
        f"unknown appearance {name!r}; choose one of {', '.join(APPEARANCE_NAMES)}"
    )


_ATLAS_SCALE = 4
_MAX_RADIUS = 32
_CACHE_MAX_BYTES = 1024 * 1024
_CACHE_MAX_ENTRIES = 128
_CHANNEL_CACHE: OrderedDict[tuple, object] = OrderedDict()
_channel_cache_bytes = 0


def _rgba(color):
    return tuple(color) if len(color) == 4 else (*color, 255)


def _channel_atlas(pygame, radius, fill, border, highlight, border_width=1.0):
    """Return one bounded square nine-patch; its centre is one pixel wide."""
    global _channel_cache_bytes
    scaled_border = max(1, int(round(border_width * _ATLAS_SCALE))) if border is not None else 0
    key = (id(pygame), radius, fill, border, highlight, scaled_border)
    cached = _CHANNEL_CACHE.get(key)
    if cached is not None:
        _CHANNEL_CACHE.move_to_end(key)
        return cached
    border_px = max(1, (scaled_border + _ATLAS_SCALE - 1) // _ATLAS_SCALE) if border is not None else 1
    corner = max(radius + 1, border_px + 1)
    side = 2 * corner + 1
    scale = _ATLAS_SCALE
    large = pygame.Surface((side * scale, side * scale), flags=pygame.SRCALPHA)
    bounds = large.get_rect()
    if fill[3] > 0:
        pygame.draw.rect(large, fill, bounds, border_radius=radius * scale)
    if border is not None:
        pygame.draw.rect(large, border, bounds, width=scaled_border, border_radius=radius * scale)
    if highlight is not None and side > 5:
        # The top inner edge supplies shallow material depth.  It is part of
        # the atlas, so clipped and complete paints use exactly the same edge.
        large.set_clip(pygame.Rect(0, 0, side * scale, 2 * scale))
        pygame.draw.rect(
            large, highlight, bounds.inflate(-2 * scale, -2 * scale),
            width=scale, border_radius=max(0, (radius - 1) * scale),
        )
        large.set_clip(None)
    atlas = pygame.transform.smoothscale(large, (side, side))
    cost = atlas.get_pitch() * atlas.get_height()
    while _CHANNEL_CACHE and (
        len(_CHANNEL_CACHE) >= _CACHE_MAX_ENTRIES
        or _channel_cache_bytes + cost > _CACHE_MAX_BYTES
    ):
        _, old = _CHANNEL_CACHE.popitem(last=False)
        _channel_cache_bytes -= old.get_pitch() * old.get_height()
    _CHANNEL_CACHE[key] = atlas
    _channel_cache_bytes += cost
    return atlas


def paint_channel(
    pygame,
    surface,
    rect,
    fill,
    *,
    radius=12,
    border=None,
    highlight=None,
    border_width=1.0,
):
    """Paint a rounded material within RECT and the caller's existing clip.

    Corners are cached at four-times resolution and filtered once.  Straight
    edges are nine-patch strips.  Each destination is clipped in Python before
    constructing a native Rect or allocating a scaled strip, even when RECT
    comes from an extreme wire coordinate.  Nothing paints outside RECT.
    """
    width, height = rect.width, rect.height
    if width <= 0 or height <= 0:
        return
    clip = surface.get_rect().clip(surface.get_clip())
    if rect.right <= clip.left or rect.left >= clip.right or rect.bottom <= clip.top or rect.top >= clip.bottom:
        return
    radius = min(max(0, radius), _MAX_RADIUS, max(0, (min(width, height) - 3) // 2))
    fill = _rgba(fill)
    border = None if border is None else _rgba(border)
    highlight = None if highlight is None else _rgba(highlight)
    if min(width, height) < 3:
        visible = pygame.Rect(
            max(rect.left, clip.left), max(rect.top, clip.top),
            min(rect.right, clip.right) - max(rect.left, clip.left),
            min(rect.bottom, clip.bottom) - max(rect.top, clip.top),
        )
        layer = pygame.Surface(visible.size, flags=pygame.SRCALPHA)
        layer.fill(fill)
        surface.blit(layer, visible)
        return
    atlas = _channel_atlas(pygame, radius, fill, border, highlight, border_width=border_width)
    side = atlas.get_width()
    corner = (side - 1) // 2
    if 2 * corner >= min(width, height):
        # Fallback if a thick border exceeds small geometry: clamp to 1px border.
        atlas = _channel_atlas(pygame, radius, fill, border, highlight, border_width=1.0)
        side = atlas.get_width()
        corner = (side - 1) // 2
    xs = (rect.left, rect.left + corner, rect.right - corner, rect.right)
    ys = (rect.top, rect.top + corner, rect.bottom - corner, rect.bottom)
    sources = (0, corner, corner + 1, side)
    for row in range(3):
        for column in range(3):
            left, top = max(xs[column], clip.left), max(ys[row], clip.top)
            right, bottom = min(xs[column + 1], clip.right), min(ys[row + 1], clip.bottom)
            if left >= right or top >= bottom:
                continue
            sx, sy = sources[column], sources[row]
            sw, sh = sources[column + 1] - sx, sources[row + 1] - sy
            # Only the centre row/column stretches.  Crop the unscaled axes
            # before scaling so a damaged corner matches a complete paint.
            if column != 1:
                sx += left - xs[column]
                sw = right - left
            if row != 1:
                sy += top - ys[row]
                sh = bottom - top
            source = atlas.subsurface(pygame.Rect(sx, sy, sw, sh))
            size = (right - left, bottom - top)
            if sw == sh == 1:
                color = source.get_at((0, 0))
                if color.a == 0:
                    continue
                if color.a == 255:
                    surface.fill(color, pygame.Rect(left, top, *size))
                    continue
            if source.get_size() != size:
                source = pygame.transform.scale(source, size)
            surface.blit(source, (left, top))


__all__ = [
    "APPEARANCE_NAMES",
    "Appearance",
    "CONSOLE_APPEARANCE",
    "CONSOLE_LAYOUT_METRICS",
    "CONSOLE_PANE_ACCENTS",
    "FLOWING_APPEARANCE",
    "PRINT_APPEARANCE",
    "PRINT_LAYOUT_METRICS",
    "PaneAccent",
    "REFERENCE_APPEARANCE",
    "get_appearance",
    "paint_channel",
]
