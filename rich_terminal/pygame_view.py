# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Pygame compositor for the retained generic draw plane.

The caller owns CELL rendering and paints the cursor after this compositor.
"""

from __future__ import annotations

import operator
from collections.abc import Mapping
from dataclasses import dataclass, replace
from itertools import repeat

from . import text_rules
from .appearance import Appearance, PaneAccent, REFERENCE_APPEARANCE, paint_channel
from .font_set import LookTypography, resolve_look_typography
from .look_console import (
    PaneAccentMap,
    PaneHeaderInfo,
    blend_rgb,
    build_pane_accents,
    clean_taskbar_label,
    console_grid_role_color,
    console_item_dot_color,
    console_item_row_height,
    console_severity_color,
    console_task_is_launcher,
    console_text_theme,
    is_calendar_grid,
    paint_chevron,
    paint_console_pane,
    paint_dot,
    paint_tracked_text,
    tracked_text_width,
)
from .look_print import (
    paint_file_icon,
    paint_folder_icon,
    paint_print_edge_borders,
    paint_print_pane,
    print_grid_role_color,
    print_selection_tint,
    print_severity_color,
    print_text_theme,
)
from .apt1 import UINT32_MAX, UINT64_MAX
from .retained_model import ResourceFormat
from .retained_scene import (
    ChromeOrientation,
    ControlKind,
    ControlState,
    ImageFit,
    StatusSeverity,
)
from .retained_view import (
    ButtonDraw,
    DialogDraw,
    DividerDraw,
    FieldDraw,
    DocumentDraw,
    GlyphRunDraw,
    ImageDraw,
    ImageResourceManifest,
    ItemViewDraw,
    MenuBarDraw,
    MenuDraw,
    MenuItemDraw,
    MenuSeparatorDraw,
    MeterDraw,
    PaneDraw,
    PlotDraw,
    PolylineDraw,
    ReadoutDraw,
    RetainedDrawPlane,
    ScrollbarDraw,
    StatusDraw,
    StatusFieldDraw,
    TabDraw,
    TabSetDraw,
    TaskBarDraw,
    TextAreaDraw,
    TextGridDraw,
    WaveformDraw,
    retained_draw_key,
)
from .semantic_content import (
    GRID_DATA_ROLES,
    SemanticContentFlag,
    SemanticTextRole,
    SemanticTextState,
    TextStyle,
)
from .semantic_items import (
    ItemColumnKind,
    ItemRole,
    ItemState,
    ItemViewRole,
    card_field_width,
    card_row_count,
)
from .semantic_dialogs import DialogLineLook
from .semantic_fields import FieldKind
from .semantic_documents import BlockKind, ContainerKind, placed_blocks

ATTR_BOLD = 0x01
ATTR_DIM = 0x02
ATTR_ITALIC = 0x04
ATTR_UNDERLINE = 0x08
ATTR_REVERSE = 0x20
ATTR_STRIKE = 0x40


@dataclass(frozen=True, slots=True)
class _WideRect:
    """Python-integer logical geometry; never passed directly into pygame."""

    left: int
    top: int
    width: int
    height: int

    @property
    def right(self) -> int:
        return self.left + self.width

    @property
    def bottom(self) -> int:
        return self.top + self.height

    @property
    def centerx(self) -> int:
        return self.left + self.width // 2

    @property
    def centery(self) -> int:
        return self.top + self.height // 2

    @property
    def size(self) -> tuple[int, int]:
        return self.width, self.height

    def move(self, x: int, y: int) -> _WideRect:
        return _WideRect(self.left + x, self.top + y, self.width, self.height)


def _wide_intersection(rect, clip) -> _WideRect:
    left = max(rect.left, clip.left)
    top = max(rect.top, clip.top)
    right = min(rect.right, clip.right)
    bottom = min(rect.bottom, clip.bottom)
    if left >= right or top >= bottom:
        return _WideRect(0, 0, 0, 0)
    return _WideRect(left, top, right - left, bottom - top)


def _bounded_pygame_rect(pygame_module, rect, clip):
    """Intersect in Python integers before constructing one SDL-backed Rect."""

    visible = _wide_intersection(rect, clip)
    if visible.width <= 0 or visible.height <= 0:
        return pygame_module.Rect(0, 0, 0, 0)
    return pygame_module.Rect(
        visible.left,
        visible.top,
        visible.width,
        visible.height,
    )


# The control palette is deliberately renderer-owned.  These values describe
# one restrained dark surface system rather than protocol state or application
# annotations; callers can continue to use the independent CELL palette.
_BAR_SURFACE = (22, 27, 35, 246)
_POPUP_SURFACE = (27, 33, 43, 255)
_BORDER = (94, 107, 126, 128)
_SHADOW = (0, 0, 0, 76)
_TITLE_IDLE = (38, 45, 57, 150)
_ROW_IDLE = (35, 42, 54, 90)
_ROW_HOVER = (53, 68, 91, 236)
_ROW_SELECTED = (37, 72, 126, 238)
_ROW_PRESSED = (42, 98, 190, 248)
_ACCENT = (78, 139, 246, 255)
_TEXT = (239, 243, 249)
_MUTED_TEXT = (157, 168, 184)
_DISABLED_TEXT = (103, 113, 128)
_SEPARATOR = (106, 118, 136, 112)
_COLLECTION_SURFACE = (18, 23, 31)
_COLLECTION_BORDER = (72, 84, 102)
_TEXT_SELECTION = (42, 75, 122)
_GRID_CELL = (26, 32, 42)
_GRID_HEADER = (34, 43, 57)
_GRID_UNAVAILABLE = (23, 28, 36)
_GRID_PRIMARY = (39, 69, 112)
_GRID_ROLE_TEXT = {
    SemanticTextRole.NUMBER: (105, 201, 220),
    SemanticTextRole.FORMULA: (116, 214, 159),
    SemanticTextRole.ERROR: (244, 139, 139),
}


@dataclass(frozen=True, slots=True)
class TextLook:
    """How a theme shows one meaning of text: a colour (None keeps the
    text's own), the bold and italic faces, and an underline colour."""

    color: tuple[int, int, int] | None = None
    bold: bool = False
    italic: bool = False
    underline: tuple[int, int, int] | None = None


# The reference theme (SEMANTIC-CONTENT-1): a colour for every meaning, the
# bold face for keywords, headings, and strong text, the italic face for
# comments and emphasis, an underline for links, and a red one for errors.
# A look never moves a character out of its slots.
REFERENCE_TEXT_THEME: dict[TextStyle, TextLook] = {
    TextStyle.KEYWORD: TextLook((110, 180, 250), bold=True),
    TextStyle.COMMENT: TextLook((135, 146, 160), italic=True),
    TextStyle.STRING: TextLook((222, 196, 132)),
    TextStyle.NUMBER: TextLook((196, 160, 250)),
    TextStyle.HEADING: TextLook((250, 170, 95), bold=True),
    TextStyle.EMPHASIS: TextLook((244, 214, 186), italic=True),
    TextStyle.STRONG: TextLook((255, 255, 255), bold=True),
    TextStyle.CODE: TextLook((140, 210, 140)),
    TextStyle.LINK: TextLook((100, 170, 250), underline=(100, 170, 250)),
    TextStyle.ERROR: TextLook((250, 125, 125), underline=(235, 75, 75)),
}

# On the blue selection material the ordinary link, error and comment
# colours are too dark. Preserve their hue and the original type styles.
_SELECTED_ITEM_THEME = {
    meaning: replace(
        look,
        color=blend_rgb(look.color, (255, 255, 255), 0.6) if look.color else None,
        underline=blend_rgb(look.underline, (255, 255, 255), 0.6) if look.underline else None,
    )
    for meaning, look in REFERENCE_TEXT_THEME.items()
}


# Public renderer-cache handoff key.  It is exactly
# ``ImageResourceManifest.key`` and deliberately includes immutable content
# metadata, not only the owner-local authority tuple.  Session/presentation
# scope remains an outer cache concern because this mapping belongs to one
# exact display offer.
ImageSurfaceKey = tuple[
    int,
    int,
    int,
    ResourceFormat,
    int,
    int,
    int,
    bytes,
]


@dataclass(frozen=True, slots=True)
class ControlIdentity:
    """Exact semantic identity used only for renderer-local interaction state."""

    owner_id: int
    owner_generation: int
    control_id: int

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "control_id"):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=1,
                    maximum=UINT64_MAX,
                ),
            )


@dataclass(frozen=True, slots=True)
class PixelRect:
    """Immutable half-open integer geometry with no pygame object ownership."""

    left: int
    top: int
    right: int
    bottom: int

    def __post_init__(self) -> None:
        for name in ("left", "top", "right", "bottom"):
            object.__setattr__(
                self,
                name,
                _integer(name, getattr(self, name), minimum=0),
            )
        if self.left >= self.right or self.top >= self.bottom:
            raise ValueError("pixel rectangle must have positive width and height")

    @property
    def width(self) -> int:
        return self.right - self.left

    @property
    def height(self) -> int:
        return self.bottom - self.top

    def contains(self, x: int, y: int) -> bool:
        horizontal = _integer("x", x, minimum=-(1 << 63), maximum=(1 << 63) - 1)
        vertical = _integer("y", y, minimum=-(1 << 63), maximum=(1 << 63) - 1)
        return (
            self.left <= horizontal < self.right
            and self.top <= vertical < self.bottom
        )


@dataclass(frozen=True, slots=True)
class ControlHitTarget:
    """One effectively enabled control in deterministic painter order."""

    identity: ControlIdentity
    kind: ControlKind
    rect: PixelRect

    def __post_init__(self) -> None:
        if not isinstance(self.identity, ControlIdentity):
            raise TypeError("identity must be ControlIdentity")
        if isinstance(self.kind, bool):
            raise TypeError("kind must not be bool")
        try:
            kind = ControlKind(self.kind)
        except (TypeError, ValueError) as exc:
            raise ValueError("kind is not a semantic control kind") from exc
        if kind not in (
            ControlKind.MENU,
            ControlKind.MENU_ITEM,
            ControlKind.TAB,
            ControlKind.TASK,
            ControlKind.LAUNCHER,
            ControlKind.FIELD,
            ControlKind.BUTTON,
        ):
            raise ValueError(
                "only MENU, MENU_ITEM, TAB, TASK, LAUNCHER, FIELD, or BUTTON can be hit targets"
            )
        object.__setattr__(self, "kind", kind)
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")


@dataclass(frozen=True, slots=True)
class FieldHitTarget(ControlHitTarget):
    """A writable field's displayed value slot and adjustment authority."""

    content_revision: int
    adjustable: bool

    def __post_init__(self) -> None:
        ControlHitTarget.__post_init__(self)
        if self.kind is not ControlKind.FIELD:
            raise ValueError("field hit target must name FIELD")
        object.__setattr__(self, "content_revision", _integer(
            "content_revision", self.content_revision, minimum=1, maximum=UINT64_MAX))
        if not isinstance(self.adjustable, bool):
            raise TypeError("adjustable must be bool")


@dataclass(frozen=True, slots=True)
class RegionOcclusion:
    """Region or popup coverage that blocks controls painted below it."""

    owner_id: int
    owner_generation: int
    region_id: int
    rect: PixelRect

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "region_id"):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=1,
                    maximum=UINT64_MAX,
                ),
            )
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")


@dataclass(frozen=True, slots=True)
class ControlSurface:
    """Renderer-laid-out control area that is not itself a target.

    A menu bar, tabset, disabled text root, or open popup blocks lower
    controls and never starts a raw pointer gesture: its pixels were laid out
    by the renderer, so the cell under them is not what the client drew.
    """

    owner_id: int
    owner_generation: int
    control_id: int
    rect: PixelRect

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "control_id"):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=1,
                    maximum=UINT64_MAX,
                ),
            )
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")


@dataclass(frozen=True, slots=True)
class TextPosition:
    """One STX1 or DOC1 position: a carried item key and a scalar boundary,
    or a TEXT field's position, whose item key is zero."""

    item_key: int
    scalar_offset: int

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "item_key",
            _integer("item_key", self.item_key, minimum=0, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "scalar_offset",
            _integer(
                "scalar_offset",
                self.scalar_offset,
                minimum=0,
                maximum=UINT32_MAX,
            ),
        )


@dataclass(frozen=True, slots=True)
class TextHitTarget:
    """One enabled TEXT_AREA or TEXT_GRID root, or a writable TEXT FIELD's
    value slot, and the layout it was painted with.

    ``rect`` is the visible root.  The anchor fields keep the unclipped root
    geometry because rows and columns are partitioned from it exactly as the
    paint pass partitioned them.  TEXT_AREA ``rows`` holds ``(row, item_key,
    text)`` for every carried row, laid out in ``direction`` exactly as the
    paint pass laid it out; TEXT_GRID ``cells`` holds ``(row, column,
    row_span, column_span, item_key, selectable)`` for every carried item
    that intersects the viewport.  ``links`` holds ``(item_key, start, end)``
    for each TEXT_AREA style run whose meaning is LINK, and ``read_only``
    whether the content is READ_ONLY, which decide when a press follows a
    link (SEMANTIC-CONTENT-1).  A TEXT FIELD target is its value slot laid
    out as one TEXT_AREA row: ``rows`` is ``((0, 0, value),)``, its viewport
    one row of the slot's cells, and its column origin the field's scroll
    (RETAINED-1 section 9.2).
    """

    identity: ControlIdentity
    kind: ControlKind
    rect: PixelRect
    anchor_left: int
    anchor_top: int
    anchor_width: int
    anchor_height: int
    content_revision: int
    viewport_row: int
    viewport_column: int
    viewport_rows: int
    viewport_columns: int
    rows: tuple[tuple[int, int, str], ...] = ()
    cells: tuple[tuple[int, int, int, int, int, bool], ...] = ()
    direction: int = text_rules.DIRECTION_AUTO
    links: tuple[tuple[int, int, int], ...] = ()
    read_only: bool = False

    def __post_init__(self) -> None:
        if not isinstance(self.identity, ControlIdentity):
            raise TypeError("identity must be ControlIdentity")
        if isinstance(self.kind, bool):
            raise TypeError("kind must not be bool")
        kind = ControlKind(self.kind)
        if kind not in (ControlKind.TEXT_AREA, ControlKind.TEXT_GRID, ControlKind.FIELD):
            raise ValueError("only TEXT_AREA, TEXT_GRID, and a TEXT FIELD are text targets")
        object.__setattr__(self, "kind", kind)
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")
        for name in ("anchor_width", "anchor_height", "viewport_rows", "viewport_columns"):
            _integer(name, getattr(self, name), minimum=1)
        for name in ("content_revision",):
            _integer(name, getattr(self, name), minimum=1, maximum=UINT64_MAX)
        _integer("direction", self.direction, minimum=0, maximum=2)
        object.__setattr__(self, "rows", tuple(sorted(self.rows)))
        object.__setattr__(self, "cells", tuple(self.cells))
        object.__setattr__(self, "links", tuple(self.links))
        object.__setattr__(self, "read_only", bool(self.read_only))

    def _index(self, origin: int, extent: int, count: int, value: int) -> int:
        """Invert ``_partition_edge``: the logical index whose span holds value."""

        index = ((value - origin) * count) // extent
        index = min(max(index, 0), count - 1)
        while index > 0 and _partition_edge(origin, extent, index, count) > value:
            index -= 1
        while (
            index + 1 < count
            and _partition_edge(origin, extent, index + 1, count) <= value
        ):
            index += 1
        return index

    def position_at(self, x: int, y: int, *, clamp: bool = False) -> TextPosition | None:
        """Map one physical point to the position this root painted there.

        With ``clamp`` a point outside the visible root is first moved to its
        nearest edge, as a drag that leaves the root does.
        """

        rect = self.rect
        if clamp:
            x = min(max(x, rect.left), rect.right - 1)
            y = min(max(y, rect.top), rect.bottom - 1)
        elif not rect.contains(x, y):
            return None
        row = self.viewport_row + self._index(
            self.anchor_top, self.anchor_height, self.viewport_rows, y
        )
        slot = self._index(self.anchor_left, self.anchor_width, self.viewport_columns, x)
        if self.kind is ControlKind.TEXT_GRID:
            column = self.viewport_column + slot
            for item_row, item_column, row_span, column_span, key, selectable in self.cells:
                if (
                    item_row <= row < item_row + row_span
                    and item_column <= column < item_column + column_span
                ):
                    return TextPosition(key, 0) if selectable else None
            return None
        # APT-1-TEXT Section 9.1: a point on a character names its start, and
        # past the content the end side names the row's end.
        above = None
        below = None
        for item_row, key, text in self.rows:
            if item_row == row:
                layout = text_rules.cached_row(text, self.direction, True)
                shift = _text_area_shift(layout, self.viewport_column, self.viewport_columns)
                return TextPosition(key, layout.position_at_column(slot - shift))
            if item_row < row:
                above = (key, len(text))
            elif below is None:
                below = key
        if above is not None:
            return TextPosition(above[0], above[1])
        if below is not None:
            return TextPosition(below, 0)
        return None

    def link_at(self, x: int, y: int) -> TextPosition | None:
        """The start of the TEXT_AREA character painted at one physical
        point, when a LINK run covers that character's first scalar."""

        if self.kind is not ControlKind.TEXT_AREA or not self.links:
            return None
        if not self.rect.contains(x, y):
            return None
        if not (self.anchor_left <= x < self.anchor_left + self.anchor_width):
            return None
        row = self.viewport_row + self._index(
            self.anchor_top, self.anchor_height, self.viewport_rows, y
        )
        slot = self._index(self.anchor_left, self.anchor_width, self.viewport_columns, x)
        for item_row, key, text in self.rows:
            if item_row != row:
                continue
            layout = text_rules.cached_row(text, self.direction, True)
            shift = _text_area_shift(layout, self.viewport_column, self.viewport_columns)
            placed = layout.character_at_column(slot - shift)
            if placed is None:
                return None
            for link_key, start, end in self.links:
                if link_key == key and start <= placed.start < end:
                    return TextPosition(key, placed.start)
            return None
        return None


@dataclass(frozen=True, slots=True)
class ItemPart:
    """One shown item as its view painted it: the item's area, and the
    disclosure mark and check box inside it when it has them."""

    item_key: int
    area: PixelRect
    selectable: bool
    disclosure: PixelRect | None = None
    expanded: bool = False
    check_box: PixelRect | None = None

    def __post_init__(self) -> None:
        _integer("item_key", self.item_key, minimum=1, maximum=UINT64_MAX)
        for name in ("area", "disclosure", "check_box"):
            value = getattr(self, name)
            if value is not None and not isinstance(value, PixelRect):
                raise TypeError(f"{name} must be PixelRect")
        if self.area is None:
            raise TypeError("area must be PixelRect")
        object.__setattr__(self, "selectable", bool(self.selectable))
        object.__setattr__(self, "expanded", bool(self.expanded))


@dataclass(frozen=True, slots=True)
class ItemHitTarget:
    """One enabled ITEM_VIEW root and the item areas its paint pass drew.

    ``item_at`` names what a press at one point asks for
    (SEMANTIC-CONTENT-1): the disclosure mark expands or collapses, the check
    box checks, and anywhere else on a selectable item selects it.
    """

    identity: ControlIdentity
    rect: PixelRect
    content_revision: int
    items: tuple[ItemPart, ...] = ()

    def __post_init__(self) -> None:
        if not isinstance(self.identity, ControlIdentity):
            raise TypeError("identity must be ControlIdentity")
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")
        _integer("content_revision", self.content_revision, minimum=1, maximum=UINT64_MAX)
        items = tuple(self.items)
        if any(not isinstance(item, ItemPart) for item in items):
            raise TypeError("items must contain only ItemPart values")
        object.__setattr__(self, "items", items)

    def item_at(self, x: int, y: int) -> tuple[str, int] | None:
        """``(action, item_key)`` for a press at one point, where action is
        "select", "expand", "collapse", or "check"; None for nothing."""

        if not self.rect.contains(x, y):
            return None
        for part in self.items:
            if not part.area.contains(x, y):
                continue
            if part.disclosure is not None and part.disclosure.contains(x, y):
                return ("collapse" if part.expanded else "expand", part.item_key)
            if part.check_box is not None and part.check_box.contains(x, y):
                return ("check", part.item_key)
            if part.selectable:
                return ("select", part.item_key)
            return None
        return None


@dataclass(frozen=True, slots=True)
class DocumentLink:
    """One link character a document's paint pass drew: where, and the
    position that names it."""

    area: PixelRect
    block_key: int
    scalar_offset: int

    def __post_init__(self) -> None:
        if not isinstance(self.area, PixelRect):
            raise TypeError("area must be PixelRect")
        _integer("block_key", self.block_key, minimum=1, maximum=UINT64_MAX)
        _integer("scalar_offset", self.scalar_offset, minimum=0, maximum=UINT32_MAX)


@dataclass(frozen=True, slots=True)
class DocumentHitTarget:
    """One enabled DOCUMENT root and the link characters its paint pass
    drew, so a press on one follows it (SEMANTIC-CONTENT-1)."""

    identity: ControlIdentity
    rect: PixelRect
    content_revision: int
    links: tuple[DocumentLink, ...] = ()

    def __post_init__(self) -> None:
        if not isinstance(self.identity, ControlIdentity):
            raise TypeError("identity must be ControlIdentity")
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")
        _integer("content_revision", self.content_revision, minimum=1, maximum=UINT64_MAX)
        links = tuple(self.links)
        if any(not isinstance(link, DocumentLink) for link in links):
            raise TypeError("links must contain only DocumentLink values")
        object.__setattr__(self, "links", links)

    def link_at(self, x: int, y: int) -> TextPosition | None:
        """The position of the link character painted at one point, or
        None."""

        if not self.rect.contains(x, y):
            return None
        for link in self.links:
            if link.area.contains(x, y):
                return TextPosition(link.block_key, link.scalar_offset)
        return None


@dataclass(frozen=True, slots=True)
class DialogHitTarget:
    """One dialog that is not a notice: a press on it goes nowhere, and a
    wheel over it scrolls its message (RETAINED-1 section 9.3)."""

    identity: ControlIdentity
    rect: PixelRect

    def __post_init__(self) -> None:
        if not isinstance(self.identity, ControlIdentity):
            raise TypeError("identity must be ControlIdentity")
        if not isinstance(self.rect, PixelRect):
            raise TypeError("rect must be PixelRect")


@dataclass(frozen=True, slots=True)
class ResidualPoint:
    """A point showing CELL or residual content, named by its cell."""

    column: int
    row: int


HitMapEntry = (
    ControlHitTarget | RegionOcclusion | ControlSurface | TextHitTarget | ItemHitTarget
    | DocumentHitTarget | DialogHitTarget
)
PointerTarget = (
    ControlHitTarget | TextHitTarget | ItemHitTarget | DocumentHitTarget | DialogHitTarget
    | ResidualPoint
)
HIT_MAP_ENTRY_TYPES = (
    ControlHitTarget,
    RegionOcclusion,
    ControlSurface,
    TextHitTarget,
    ItemHitTarget,
    DocumentHitTarget,
    DialogHitTarget,
)


def _validated_hit_entries(hit_entries) -> tuple[HitMapEntry, ...]:
    entries = tuple(hit_entries)
    if any(not isinstance(entry, HIT_MAP_ENTRY_TYPES) for entry in entries):
        raise TypeError(
            "hit_entries must contain only ControlHitTarget, RegionOcclusion, "
            "ControlSurface, TextHitTarget, ItemHitTarget, DocumentHitTarget, or "
            "DialogHitTarget values"
        )
    return entries


def hit_test_hit_map(
    hit_entries: tuple[HitMapEntry, ...],
    x: int,
    y: int,
) -> ControlHitTarget | None:
    """Resolve one painter-ordered immutable map without region click-through."""

    for entry in reversed(hit_entries):
        if not entry.rect.contains(x, y):
            continue
        if isinstance(entry, ControlHitTarget):
            return entry
        return None
    return None


def resolve_pointer(
    hit_entries: tuple[HitMapEntry, ...],
    x: int,
    y: int,
    *,
    cell_width: int,
    cell_height: int,
) -> PointerTarget | None:
    """Resolve where one point on the composed terminal surface may go.

    An activatable control, a text root, or a dialog wins in reverse painter
    order.  A control surface (menu bar, tabset, popup, disabled text root,
    notice) swallows the point.  A region barrier, or no entry at all, means the point shows CELL
    or residual content, so a raw pointer gesture may name its cell.
    """

    cell_w = _integer("cell_width", cell_width, minimum=1)
    cell_h = _integer("cell_height", cell_height, minimum=1)
    for entry in reversed(hit_entries):
        if not entry.rect.contains(x, y):
            continue
        if isinstance(
            entry,
            (ControlHitTarget, TextHitTarget, ItemHitTarget, DocumentHitTarget, DialogHitTarget),
        ):
            return entry
        if isinstance(entry, ControlSurface):
            return None
        break
    if x < 0 or y < 0:
        return None
    return ResidualPoint(x // cell_w, y // cell_h)


@dataclass(frozen=True, slots=True)
class PaintedDraw:
    """One draw of a composed frame, as a later partial repaint needs it.

    ``key`` is the draw's identity in its region.  ``extent`` holds every
    pixel the draw may change, or is None when it changes none.  ``entries``
    are its hit entries and ``popup_entries`` those of the popups it opened,
    which the region's popup pass adds after all of its draws.
    """

    key: tuple[str, int]
    extent: PixelRect | None
    entries: tuple[HitMapEntry, ...] = ()
    popup_entries: tuple[HitMapEntry, ...] = ()


@dataclass(frozen=True, slots=True)
class PaintedRegion:
    """One region of a composed frame: its full viewport, its occlusion
    entry, and its draws in painter order."""

    key: tuple[int, int, int]
    viewport: PixelRect | None
    occlusion: tuple[HitMapEntry, ...]
    draws: tuple[PaintedDraw, ...]

    def entries(self) -> tuple[HitMapEntry, ...]:
        """The region's hit entries in the composition's painter order."""

        return (
            *self.occlusion,
            *(entry for draw in self.draws for entry in draw.entries),
            *(entry for draw in self.draws for entry in draw.popup_entries),
        )


@dataclass(frozen=True, slots=True)
class CompositeDrawResult:
    """One completed paint pass and its immutable semantic hit map.

    ``hit_entries`` is stored in back-to-front painter order.  A region's
    barrier precedes its own controls, and each menu bar, tabset, or popup
    surface precedes its targets; an enabled text root is its own target.
    Reverse testing lets enabled controls win while blocking input through
    covered padding or disabled controls.  ``hit_targets`` remains a filtered
    inspection view; barriers are never represented as fake controls.
    """

    surface: object
    hit_entries: tuple[HitMapEntry, ...]
    # How the retained plane was painted, region by region, for a partial
    # repaint of the next frame; empty when no plane was composed.
    regions: tuple[PaintedRegion, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "hit_entries",
            _validated_hit_entries(self.hit_entries),
        )
        regions = tuple(self.regions)
        if any(not isinstance(region, PaintedRegion) for region in regions):
            raise TypeError("regions must contain only PaintedRegion values")
        object.__setattr__(self, "regions", regions)

    @property
    def hit_targets(self) -> tuple[ControlHitTarget, ...]:
        """Control-only compatibility/inspection view of the exact hit map."""

        return tuple(
            entry
            for entry in self.hit_entries
            if isinstance(entry, ControlHitTarget)
        )

    def hit_test(self, x: int, y: int) -> ControlHitTarget | None:
        return hit_test_hit_map(self.hit_entries, x, y)


@dataclass(frozen=True, slots=True)
class _MenuMetrics:
    font_height: int
    horizontal_padding: int
    vertical_padding: int
    gap: int
    popup_padding: int
    check_column: int
    shortcut_gap: int
    title_height: int
    row_height: int
    separator_height: int
    corner_radius: int
    shadow_offset: int


@dataclass(frozen=True, slots=True)
class _MenuPopup:
    """One open popup deferred until its region's ordinary paint is complete."""

    anchor: _WideRect
    viewport: object
    menu: MenuDraw
    title: _WideRect
    metrics: _MenuMetrics
    root_enabled: bool


def _integer(name: str, value, *, minimum: int, maximum: int | None = None) -> int:
    if isinstance(value, bool):
        raise TypeError(f"{name} must be an integer, not bool")
    try:
        result = operator.index(value)
    except TypeError as exc:
        raise TypeError(f"{name} must be an integer") from exc
    if result < minimum or (maximum is not None and result > maximum):
        upper = "unbounded" if maximum is None else str(maximum)
        raise ValueError(f"{name} must be between {minimum} and {upper}")
    return int(result)


def unorm_low_edge(value: int, extent: int) -> int:
    normalized = _integer("value", value, minimum=0, maximum=UINT32_MAX)
    pixels = _integer("extent", extent, minimum=0)
    return (normalized * pixels) // UINT32_MAX


def unorm_high_edge(value: int, extent: int) -> int:
    normalized = _integer("value", value, minimum=0, maximum=UINT32_MAX)
    pixels = _integer("extent", extent, minimum=0)
    numerator = normalized * pixels
    return (numerator + UINT32_MAX - 1) // UINT32_MAX


def _rgb(color):
    return color.red, color.green, color.blue


def _bounds_rect(pygame_module, parent_rect, bounds, cell_width, cell_height):
    """Resolve CELL_RECT32 without rewriting it to the current viewport."""

    return _WideRect(
        parent_rect.left + bounds.cell_x * cell_width,
        parent_rect.top + bounds.cell_y * cell_height,
        bounds.cell_cols * cell_width,
        bounds.cell_rows * cell_height,
    )


def _object_rect(pygame_module, region, region_rect, draw):
    cell_width = region_rect.width // region.logical_cols
    cell_height = region_rect.height // region.logical_rows
    parent = region_rect
    for bounds in draw.parent_bounds:
        parent = _bounds_rect(
            pygame_module,
            parent,
            bounds,
            cell_width,
            cell_height,
        )
    return _bounds_rect(
        pygame_module,
        parent,
        draw.bounds,
        cell_width,
        cell_height,
    )


def _region_viewport(pygame_module, surface, region, region_rect):
    """Resolve the independent physical clip in selected-surface cells."""

    viewport = surface.get_rect().clip(surface.get_clip())
    if not region.clipped:
        return viewport
    if region.clip_cols == 0:
        return pygame_module.Rect(0, 0, 0, 0)
    cell_width = region_rect.width // region.logical_cols
    cell_height = region_rect.height // region.logical_rows
    physical_clip = _WideRect(
        region.clip_x * cell_width,
        region.clip_y * cell_height,
        region.clip_cols * cell_width,
        region.clip_rows * cell_height,
    )
    return _bounded_pygame_rect(pygame_module, physical_clip, viewport)


_OBJECT_DRAWS = (
    GlyphRunDraw,
    PolylineDraw,
    ImageDraw,
    PaneDraw,
    ReadoutDraw,
    MeterDraw,
    StatusDraw,
    StatusFieldDraw,
    ScrollbarDraw,
    DividerDraw,
    PlotDraw,
    WaveformDraw,
)
_ROOT_CONTROLS = (
    TextAreaDraw, TextGridDraw, ItemViewDraw, TabSetDraw, TaskBarDraw, FieldDraw, DocumentDraw,
    DialogDraw, ButtonDraw,
)


def _draw_extent(
    pygame_module,
    region,
    region_rect,
    viewport,
    draw,
    cell_width: int,
    cell_height: int,
    control_font,
) -> PixelRect | None:
    """Every pixel DRAW may change, from the rules its painter clips by.

    VIEWPORT is the region's viewport on the full frame.  An object paints
    within its object rectangle and a root control within its anchor.  A
    menu bar paints its anchor and the shadow below it, and while one of its
    menus is open, popups anywhere in the viewport.
    """

    if isinstance(draw, ImageDraw):
        painted = _image_painted_rect(pygame_module, region, region_rect, draw)
    elif isinstance(draw, _OBJECT_DRAWS):
        painted = _object_rect(pygame_module, region, region_rect, draw)
    elif isinstance(draw, _ROOT_CONTROLS):
        painted = _bounds_rect(
            pygame_module,
            region_rect,
            draw.bounds,
            region_rect.width // region.logical_cols,
            region_rect.height // region.logical_rows,
        )
    elif isinstance(draw, MenuBarDraw):
        if any(menu.state & ControlState.OPEN for menu in draw.menus):
            painted = viewport
        else:
            anchor = _bounds_rect(
                pygame_module, region_rect, draw.bounds, cell_width, cell_height
            )
            shadow = _menu_metrics(control_font, cell_width, cell_height).shadow_offset
            painted = _WideRect(
                anchor.left, anchor.top, anchor.width, anchor.height + shadow
            )
    else:  # Legitimate newer kinds remain fail-closed until implemented.
        raise TypeError("unsupported retained draw value")
    visible = _bounded_pygame_rect(pygame_module, painted, viewport)
    if visible.width <= 0 or visible.height <= 0:
        return None
    return _pixel_rect(visible)


def _font_height(font, fallback: int) -> int:
    for accessor_name in ("get_linesize", "get_height"):
        accessor = getattr(font, accessor_name, None)
        if callable(accessor):
            try:
                value = operator.index(accessor())
            except (TypeError, ValueError):
                continue
            if value > 0:
                return int(value)
    size = getattr(font, "size", None)
    if callable(size):
        measured = size("Mg")
        if (
            isinstance(measured, (tuple, list))
            and len(measured) == 2
            and not isinstance(measured[1], bool)
        ):
            try:
                value = operator.index(measured[1])
            except TypeError:
                pass
            else:
                if value > 0:
                    return int(value)
    return fallback


def _text_width(font, text: str) -> int:
    size = getattr(font, "size", None)
    if callable(size):
        measured = size(text)
        if (
            isinstance(measured, (tuple, list))
            and len(measured) == 2
            and not isinstance(measured[0], bool)
        ):
            try:
                value = operator.index(measured[0])
            except TypeError:
                pass
            else:
                if value >= 0:
                    return int(value)
    raise TypeError(
        "control font must expose non-rendering size() text measurement"
    )


def _menu_metrics(font, cell_width: int, cell_height: int) -> _MenuMetrics:
    font_height = _font_height(font, cell_height)
    horizontal_padding = max(5, font_height // 2, cell_width // 3)
    vertical_padding = max(3, font_height // 4)
    gap = max(2, font_height // 5)
    popup_padding = max(4, font_height // 3)
    check_column = max(font_height, cell_width)
    shortcut_gap = max(8, font_height // 2)
    return _MenuMetrics(
        font_height=font_height,
        horizontal_padding=horizontal_padding,
        vertical_padding=vertical_padding,
        gap=gap,
        popup_padding=popup_padding,
        check_column=check_column,
        shortcut_gap=shortcut_gap,
        title_height=font_height + 2 * vertical_padding,
        row_height=font_height + 2 * vertical_padding,
        separator_height=max(5, font_height // 2),
        corner_radius=max(3, font_height // 3),
        shadow_offset=max(2, font_height // 5),
    )


def _rounded_rect(
    pygame_module,
    surface,
    rect,
    color,
    *,
    radius: int,
    width: int = 0,
) -> None:
    if rect.width <= 0 or rect.height <= 0:
        return
    radius = min(max(0, radius), rect.width // 2, rect.height // 2)
    rgba = tuple(color)
    if len(rgba) == 4 and rgba[3] == 0:
        return
    viewport = surface.get_rect().clip(surface.get_clip())
    visible = _bounded_pygame_rect(pygame_module, rect, viewport)
    if visible.width <= 0 or visible.height <= 0:
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    # Only true edges within one corner/border influence radius of the visible
    # pixels.  Replace farther edges outside that influence band before the
    # geometry enters pygame's signed native Rect storage.
    maximum_margin = 2 * max(viewport.width, viewport.height, 1) + 2
    margin = min(max(radius, width) + 2, maximum_margin)
    safe_left = max(rect.left, visible.left - margin)
    safe_top = max(rect.top, visible.top - margin)
    safe_right = min(rect.right, visible.right + margin)
    safe_bottom = min(rect.bottom, visible.bottom + margin)
    shifted = pygame_module.Rect(
        safe_left - visible.left,
        safe_top - visible.top,
        safe_right - safe_left,
        safe_bottom - safe_top,
    )
    pygame_module.draw.rect(
        layer,
        rgba if len(rgba) == 4 else (*rgba[:3], 0xFF),
        shifted,
        width=width,
        border_radius=min(radius, maximum_margin),
    )
    surface.blit(layer, visible)


def _flow_root(pygame_module, surface, rect, appearance, *, radius=12, selected=False):
    """Opaque backing plus an inset channel, without taking content slots."""
    visible = _bounded_pygame_rect(pygame_module, rect, surface.get_rect().clip(surface.get_clip()))
    if visible.width <= 0 or visible.height <= 0:
        return
    surface.fill(appearance.surface, visible)
    paint_channel(
        pygame_module, surface, rect, appearance.surface, radius=radius,
        border=appearance.accent if selected else appearance.border,
        highlight=appearance.highlight,
    )


def _flow_text_radius(inset):
    """Keep the curve and its antialiased border outside reserved text space."""
    return max(0, inset - 1)


def _flow_button_material(rect, metrics):
    """Separate button paint from its container without moving text or hits."""
    inset_x = min(2, max(0, metrics.horizontal_padding - 1),
                  max(0, (rect.width - 1) // 2))
    inset_y = min(2, max(0, (rect.height - metrics.font_height) // 2))
    material = _WideRect(rect.left + inset_x, rect.top + inset_y,
                         rect.width - 2 * inset_x, rect.height - 2 * inset_y)
    return material, _flow_text_radius(metrics.horizontal_padding - inset_x)


def _flow_pill(pygame_module, surface, rect, appearance, *, selected=False, bright=False,
               radius=24):
    paint_channel(
        pygame_module, surface, rect,
        appearance.accent if bright else appearance.selection if selected else appearance.channel,
        radius=min(radius, rect.height // 2),
        border=appearance.accent if selected else appearance.border,
        highlight=appearance.highlight if not bright else None,
    )


def _flow_outline(pygame_module, surface, rect, appearance, *, selected=False, radius=12):
    paint_channel(
        pygame_module, surface, rect, (0, 0, 0, 0), radius=radius,
        border=appearance.accent if selected else appearance.border,
        highlight=appearance.highlight,
    )


def _clip_line_segment(start, end, clip, padding: int):
    """Cohen-Sutherland clip in Python integers before calling pygame."""

    left = clip.left - padding
    top = clip.top - padding
    right = clip.right - 1 + padding
    bottom = clip.bottom - 1 + padding
    x0, y0 = start
    x1, y1 = end

    def code(x, y):
        result = 0
        if x < left:
            result |= 1
        elif x > right:
            result |= 2
        if y < top:
            result |= 4
        elif y > bottom:
            result |= 8
        return result

    for _ in range(16):
        code0 = code(x0, y0)
        code1 = code(x1, y1)
        if not (code0 | code1):
            return (x0, y0), (x1, y1)
        if code0 & code1:
            return None
        outside = code0 or code1
        if outside & 8:
            if y1 == y0:
                return None
            x = x0 + (x1 - x0) * (bottom - y0) // (y1 - y0)
            y = bottom
        elif outside & 4:
            if y1 == y0:
                return None
            x = x0 + (x1 - x0) * (top - y0) // (y1 - y0)
            y = top
        elif outside & 2:
            if x1 == x0:
                return None
            y = y0 + (y1 - y0) * (right - x0) // (x1 - x0)
            x = right
        else:
            if x1 == x0:
                return None
            y = y0 + (y1 - y0) * (left - x0) // (x1 - x0)
            x = left
        if outside == code0:
            if (x, y) == (x0, y0):
                return None
            x0, y0 = x, y
        else:
            if (x, y) == (x1, y1):
                return None
            x1, y1 = x, y
    return None


def _alpha_line(pygame_module, surface, color, start, end, *, width: int = 1) -> None:
    rgba = tuple(color)
    if len(rgba) == 4 and rgba[3] == 0:
        return
    visible = surface.get_rect().clip(surface.get_clip())
    if visible.width <= 0 or visible.height <= 0:
        return
    native_width = min(max(1, width), 2 * max(visible.width, visible.height) + 1)
    clipped = _clip_line_segment(start, end, visible, native_width)
    if clipped is None:
        return
    safe_start, safe_end = clipped
    if len(rgba) != 4 or rgba[3] == 0xFF:
        pygame_module.draw.line(
            surface,
            rgba[:3],
            safe_start,
            safe_end,
            native_width,
        )
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    pygame_module.draw.line(
        layer,
        rgba,
        (safe_start[0] - visible.left, safe_start[1] - visible.top),
        (safe_end[0] - visible.left, safe_end[1] - visible.top),
        native_width,
    )
    surface.blit(layer, visible)


def _paint_text(
    pygame_module,
    surface,
    font,
    text: str,
    color,
    *,
    left: int | None = None,
    right: int | None = None,
    center_y: int,
) -> None:
    if not text:
        return
    viewport = surface.get_rect().clip(surface.get_clip())
    if viewport.width <= 0 or viewport.height <= 0:
        return
    tab_advance = max(1, _text_width(font, " ") * 4)
    text_width = sum(
        _scalar_advance(font, character, tab_advance)
        for character in _label_characters(text)
    )
    if right is not None:
        logical_left = right - text_width
        logical_right = right
    elif left is not None:
        logical_left = left
        logical_right = left + text_width
    else:
        raise ValueError("control text needs a left or right edge")
    font_height = _font_height(font, viewport.height)
    _paint_bounded_text(
        pygame_module,
        surface,
        font,
        text,
        color,
        viewport,
        left=logical_left,
        right=logical_right,
        top=center_y - font_height // 2,
        bottom=center_y - font_height // 2 + font_height,
        tab_advance=tab_advance,
    )


def _partition_edge(origin: int, extent: int, index: int, count: int) -> int:
    """Map one logical edge with exact integer arithmetic and no float drift."""

    return origin + (index * extent) // count


def _semantic_root_rects(
    pygame_module,
    surface,
    region,
    region_rect,
    bounds,
):
    """Return stable root geometry and its physical clip without reflowing it."""

    cell_width = region_rect.width // region.logical_cols
    cell_height = region_rect.height // region.logical_rows
    anchor = _bounds_rect(
        pygame_module,
        region_rect,
        bounds,
        cell_width,
        cell_height,
    )
    viewport = _region_viewport(
        pygame_module,
        surface,
        region,
        region_rect,
    )
    return anchor, _bounded_pygame_rect(pygame_module, anchor, viewport)


def _scalar_advance(font, character: str, tab_advance: int) -> int:
    if character == "\t":
        return tab_advance
    return max(1, _text_width(font, character))


def _label_characters(text: str, direction: int = text_rules.DIRECTION_AUTO):
    """Renderer-laid-out text in visual order, one display text per
    character (APT-1-TEXT Section 10): one paragraph in DIRECTION,
    reordered, mirrored, and joined.  Plain ASCII in an LTR or AUTO
    paragraph is already in visual order, one scalar per character."""

    if text.isascii() and direction != text_rules.DIRECTION_RTL:
        return text
    return [placed.text for placed in text_rules.cached_row(text, direction, True).characters]


def _label_rtl(text: str, direction: int = text_rules.DIRECTION_AUTO) -> bool:
    """Whether renderer-laid-out text is one paragraph that resolves right
    to left (APT-1-TEXT Section 10)."""

    if direction == text_rules.DIRECTION_RTL:
        return True
    if direction == text_rules.DIRECTION_LTR or text.isascii():
        return False
    return text_rules.cached_row(text, direction, True).rtl


def _label_left(
    font,
    text: str,
    left: int,
    right: int,
    tab_advance: int,
    *,
    center: bool = False,
    direction: int = text_rules.DIRECTION_AUTO,
) -> int:
    """Where renderer-laid-out text starts between LEFT and RIGHT: at its
    paragraph's start edge, or centred when CENTER and it fits.  Text wider
    than the room is clipped at its end side, so its start stays in view:
    the right edge for a paragraph that runs right to left, else the left."""

    width = sum(
        _scalar_advance(font, character, tab_advance)
        for character in _label_characters(text, direction)
    )
    room = right - left
    if center and width <= room:
        return left + (room - width) // 2
    return right - width if _label_rtl(text, direction) else left


def _bounded_text_width(
    font,
    text: str,
    maximum: int,
    tab_advance: int,
    direction: int = text_rules.DIRECTION_AUTO,
) -> int:
    """Measure only until a renderer-owned pixel bound has been exceeded."""

    width = 0
    for character in _label_characters(text, direction):
        advance = _scalar_advance(font, character, tab_advance)
        if width > maximum - advance:
            return maximum + 1
        width += advance
    return width


def _paint_bounded_text(
    pygame_module,
    surface,
    font,
    text: str,
    color,
    visible_rect,
    *,
    left: int,
    right: int,
    top: int,
    bottom: int,
    tab_advance: int,
    direction: int = text_rules.DIRECTION_AUTO,
) -> None:
    """Paint laid-out text a character at a time, in visual order, so
    clipping never creates a huge text surface."""

    if (
        right <= left
        or bottom <= top
        or visible_rect.width <= 0
        or visible_rect.height <= 0
    ):
        return
    prior_clip = surface.get_clip()
    clip = visible_rect.clip(prior_clip)
    if clip.width <= 0 or clip.height <= 0:
        return
    cursor = left
    center_y = top + (bottom - top) // 2
    try:
        for character in _label_characters(text, direction):
            if cursor >= right:
                break
            advance = _scalar_advance(font, character, tab_advance)
            slot_right = min(cursor + advance, right)
            if (
                character != "\t"
                and cursor < clip.right
                and slot_right > clip.left
            ):
                rgba = tuple(color)
                if len(rgba) == 4 and rgba[3] == 0:
                    cursor += advance
                    continue
                glyph = font.render(character, True, rgba[:3])
                if len(rgba) == 4 and rgba[3] != 0xFF:
                    glyph = glyph.copy()
                    glyph.fill(
                        (255, 255, 255, rgba[3]),
                        special_flags=pygame_module.BLEND_RGBA_MULT,
                    )
                glyph_rect = glyph.get_rect()
                glyph_left = cursor
                glyph_top = center_y - glyph_rect.height // 2
                paint_left = max(glyph_left, cursor, clip.left)
                paint_top = max(glyph_top, clip.top)
                paint_right = min(
                    glyph_left + glyph_rect.width,
                    slot_right,
                    clip.right,
                )
                paint_bottom = min(glyph_top + glyph_rect.height, clip.bottom)
                if paint_left < paint_right and paint_top < paint_bottom:
                    source = pygame_module.Rect(
                        paint_left - glyph_left,
                        paint_top - glyph_top,
                        paint_right - paint_left,
                        paint_bottom - paint_top,
                    )
                    surface.blit(glyph, (paint_left, paint_top), source)
            cursor += advance
    finally:
        surface.set_clip(prior_clip)


def _blit_bounded_surface(pygame_module, destination, source, left: int, top: int, clip):
    """Crop one source before any destination coordinate enters pygame."""

    source_width, source_height = source.get_size()
    paint_left = max(left, clip.left)
    paint_top = max(top, clip.top)
    paint_right = min(left + source_width, clip.right)
    paint_bottom = min(top + source_height, clip.bottom)
    if paint_left >= paint_right or paint_top >= paint_bottom:
        return
    source_rect = pygame_module.Rect(
        paint_left - left,
        paint_top - top,
        paint_right - paint_left,
        paint_bottom - paint_top,
    )
    destination.blit(source, (paint_left, paint_top), source_rect)


def _clipped_python_rect(
    pygame_module,
    left: int,
    top: int,
    right: int,
    bottom: int,
    clip,
):
    """Clip unbounded Python edges before constructing an SDL-backed Rect."""

    clipped_left = max(left, clip.left)
    clipped_top = max(top, clip.top)
    clipped_right = min(right, clip.right)
    clipped_bottom = min(bottom, clip.bottom)
    if clipped_left >= clipped_right or clipped_top >= clipped_bottom:
        return None
    return pygame_module.Rect(
        clipped_left,
        clipped_top,
        clipped_right - clipped_left,
        clipped_bottom - clipped_top,
    )


def _paint_clipped_border(
    pygame_module,
    surface,
    color,
    *,
    left: int,
    top: int,
    right: int,
    bottom: int,
    width: int,
    clip,
) -> None:
    """Paint only true logical border strips that intersect the physical clip."""

    thickness = min(width, max(0, right - left), max(0, bottom - top))
    if thickness <= 0:
        return
    strips = (
        (left, top, right, min(bottom, top + thickness)),
        (left, max(top, bottom - thickness), right, bottom),
        (left, top, min(right, left + thickness), bottom),
        (max(left, right - thickness), top, right, bottom),
    )
    for strip in strips:
        rectangle = _clipped_python_rect(
            pygame_module,
            *strip,
            clip,
        )
        if rectangle is not None:
            surface.fill(color, rectangle)


def _pixel_rect(rect) -> PixelRect:
    return PixelRect(rect.left, rect.top, rect.right, rect.bottom)


def _identity(region, control_id: int) -> ControlIdentity:
    return ControlIdentity(region.owner_id, region.owner_generation, control_id)


def _matches(identity: ControlIdentity, candidate: ControlIdentity | None) -> bool:
    return candidate is not None and identity == candidate


def _control_surface(
    identity: ControlIdentity,
    state: ControlState,
    *,
    effectively_enabled: bool,
    hovered: ControlIdentity | None,
    pressed: ControlIdentity | None,
):
    if not effectively_enabled:
        return None
    if _matches(identity, pressed):
        return _ROW_PRESSED
    if _matches(identity, hovered):
        return _ROW_HOVER
    if state & (ControlState.OPEN | ControlState.SELECTED):
        return _ROW_SELECTED
    return None


def _draw_checkmark(
    pygame_module,
    surface,
    rect,
    metrics: _MenuMetrics,
    color,
    *,
    left_override: int | None = None,
    size_override: int | None = None,
) -> None:
    size = (
        size_override
        if size_override is not None
        else max(5, min(metrics.font_height, rect.height) * 2 // 3)
    )
    left = (
        left_override
        if left_override is not None
        else rect.left + metrics.popup_padding + max(0, (metrics.check_column - size) // 2)
    )
    top = rect.centery - size // 2
    thickness = max(2 if size >= 11 else 1, size // 6)
    points = (
        (left, top + size // 2),
        (left + size // 3, top + size - 1),
        (left + size, top),
    )
    _alpha_line(
        pygame_module,
        surface,
        (*tuple(color)[:3], 0xFF),
        points[0],
        points[1],
        width=thickness,
    )
    _alpha_line(
        pygame_module,
        surface,
        (*tuple(color)[:3], 0xFF),
        points[1],
        points[2],
        width=thickness,
    )


def _popup_look_layout(
    font,
    shortcut_font,
    metrics: _MenuMetrics,
    cell_height: int,
    appearance: Appearance,
) -> tuple[int, int, int, int, int, int, int]:
    """Return (inset_x, inset_y, pad_x, check_col, row_h, sep_h, shortcut_gap) for popups."""
    fh = _font_height(font, metrics.font_height)
    if appearance.is_print:
        row_h = max(metrics.row_height, min(cell_height * 2, fh * 2 + 12))
        sep_h = max(10, min(14, cell_height // 2 + 2))
        pad_x = max(14, fh)
        check_col = max(18, fh + 4)
        shortcut_gap = max(24, fh + 10)
        return 3, 3, pad_x, check_col, row_h, sep_h, shortcut_gap
    if appearance.is_console:
        row_h = max(metrics.row_height, min(int(round(cell_height * 1.9)), fh * 2 + 10))
        sep_h = max(10, min(14, cell_height // 2 + 2))
        pad_x = max(16, fh)
        check_col = max(16, fh + 2)
        shortcut_gap = max(24, fh + 10)
        return 8, 8, pad_x, check_col, row_h, sep_h, shortcut_gap
    return (
        metrics.popup_padding,
        metrics.popup_padding,
        metrics.popup_padding,
        metrics.check_column,
        max(metrics.row_height, fh + 2 * metrics.vertical_padding),
        metrics.separator_height,
        max(metrics.shortcut_gap, fh),
    )


def _popup_dimensions(
    font,
    menu: MenuDraw,
    metrics: _MenuMetrics,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    shortcut_font=None,
    cell_height: int = 20,
) -> tuple[int, int]:
    sc_font = font if shortcut_font is None else shortcut_font
    inset_x, inset_y, pad_x, check_col, row_h, sep_h, shortcut_gap = _popup_look_layout(
        font, sc_font, metrics, cell_height, appearance
    )
    label_width = _text_width(font, menu.label)
    shortcut_width = 0
    has_checked = False
    height = 2 * inset_y
    for entry in menu.entries:
        if isinstance(entry, MenuSeparatorDraw):
            height += sep_h
            continue
        label_width = max(label_width, _text_width(font, entry.label))
        shortcut_width = max(shortcut_width, _text_width(sc_font, entry.shortcut))
        if entry.state & ControlState.CHECKED:
            has_checked = True
        height += row_h
    # Each item is inset from the popup. Its label and shortcut are padded
    # again inside that row, even when the two distances happen to match.
    width = 2 * inset_x + 2 * pad_x + label_width
    if appearance.is_console:
        trailing = max(shortcut_width, check_col if has_checked else 0)
        if trailing:
            width += shortcut_gap + trailing
    else:
        width += check_col + metrics.gap
        if shortcut_width:
            width += shortcut_gap + shortcut_width
    if appearance.is_console or appearance.is_print:
        width = max(width, row_h * 5)
    return width, height


def _popup_gap(appearance, metrics):
    return 0 if appearance.is_print else 4 if appearance.is_console else metrics.gap


def _popup_rect(
    pygame_module,
    anchor,
    title_rect,
    viewport,
    width: int,
    height: int,
    metrics,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
):
    gap = _popup_gap(appearance, metrics)
    below_top = anchor.bottom + gap
    space_below = max(0, viewport.bottom - below_top)
    space_above = max(0, anchor.top - gap - viewport.top)
    if height <= space_below or space_below >= space_above:
        top = below_top
    else:
        top = anchor.top - gap - height

    left = title_rect.left
    if width <= viewport.width:
        left = min(max(left, viewport.left), viewport.right - width)
    else:
        left = viewport.left
    return _WideRect(left, top, width, height)


def _paint_popup(
    pygame_module,
    surface,
    font,
    region,
    anchor,
    viewport,
    menu: MenuDraw,
    title_rect,
    metrics: _MenuMetrics,
    *,
    root_enabled: bool,
    hovered: ControlIdentity | None,
    pressed: ControlIdentity | None,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    typography: LookTypography | None = None,
    cell_height: int = 20,
) -> list[HitMapEntry]:
    console = appearance.is_console
    is_print = appearance.is_print
    item_font = typography.popup if typography is not None else font
    item_strong = typography.popup_strong if typography is not None else font
    shortcut_font = typography.meta if typography is not None else font
    inset_x, inset_y, pad_x, check_col, row_h, sep_h, shortcut_gap = _popup_look_layout(
        item_font, shortcut_font, metrics, cell_height, appearance
    )
    width, height = _popup_dimensions(
        item_font,
        menu,
        metrics,
        appearance=appearance,
        shortcut_font=shortcut_font,
        cell_height=cell_height,
    )
    # Long menus must fit the pane that owns their hit targets. Give
    # back padding before clipping a command. Keep a full line of type.
    available = max(viewport.bottom - anchor.bottom, anchor.top - viewport.top)
    available -= _popup_gap(appearance, metrics)
    if height > available:
        separators = sum(isinstance(entry, MenuSeparatorDraw) for entry in menu.entries)
        commands = len(menu.entries) - separators
        if commands:
            room = available - 2 * inset_y
            line = max(_font_height(item_font, cell_height), _font_height(shortcut_font, cell_height))
            if separators:
                sep_h = max(1, min(sep_h, (room - commands * line) // separators))
            row_h = min(row_h, max(line, (room - separators * sep_h) // commands))
            height = 2 * inset_y + row_h * commands + sep_h * separators
    popup = _popup_rect(
        pygame_module,
        anchor,
        title_rect,
        viewport,
        width,
        height,
        metrics,
        appearance=appearance,
    )
    visible_popup = _bounded_pygame_rect(pygame_module, popup, viewport)
    if visible_popup.width <= 0 or visible_popup.height <= 0:
        return []

    accent_triad = pane_accent or appearance.pane_accent(0)
    if console:
        popup_radius = min(22, max(12, row_h // 2 + 4))
        paint_channel(
            pygame_module,
            surface,
            popup,
            appearance.popup_surface,
            radius=popup_radius,
            border=accent_triad.accent,
            border_width=1.5,
        )
    elif is_print:

        surface.fill(appearance.popup_surface, visible_popup)
        _paint_clipped_border(
            pygame_module,
            surface,
            appearance.border,
            left=popup.left,
            top=popup.top,
            right=popup.right,
            bottom=popup.bottom,
            width=3,
            clip=visible_popup,
        )
    elif appearance.flowing:
        _flow_root(pygame_module, surface, popup, appearance,
                   radius=_flow_text_radius(metrics.popup_padding))
    else:
        shadow = popup.move(metrics.shadow_offset, metrics.shadow_offset)
        _rounded_rect(
            pygame_module,
            surface,
            shadow,
            _SHADOW,
            radius=metrics.corner_radius + 1,
        )
        _rounded_rect(
            pygame_module,
            surface,
            popup,
            _POPUP_SURFACE,
            radius=metrics.corner_radius,
        )
        _rounded_rect(
            pygame_module,
            surface,
            popup,
            _BORDER,
            radius=metrics.corner_radius,
            width=1,
        )

    menu_enabled = root_enabled and bool(menu.state & ControlState.ENABLED)
    entries: list[HitMapEntry] = [
        ControlSurface(
            region.owner_id,
            region.owner_generation,
            menu.control_id,
            _pixel_rect(visible_popup),
        )
    ]
    row_top = popup.top + inset_y
    for entry in menu.entries:
        if isinstance(entry, MenuSeparatorDraw):
            separator = _WideRect(
                popup.left + inset_x,
                row_top,
                max(0, popup.width - 2 * inset_x),
                sep_h,
            )
            if separator.width:
                if is_print:
                    sep_rect = _clipped_python_rect(
                        pygame_module,
                        popup.left + 3,
                        separator.centery - 1,
                        popup.right - 3,
                        separator.centery + 1,
                        visible_popup,
                    )
                    if sep_rect is not None:
                        surface.fill(appearance.border, sep_rect)
                elif console:
                    sep_inset = min(14, max(0, separator.width // 8))
                    sep_rect = _clipped_python_rect(
                        pygame_module,
                        separator.left + sep_inset,
                        separator.centery,
                        separator.right - sep_inset,
                        separator.centery + 1,
                        visible_popup,
                    )
                    if sep_rect is not None:
                        surface.fill(appearance.border, sep_rect)
                else:
                    ref_left = popup.left + metrics.popup_padding + metrics.check_column
                    ref_right = popup.right - metrics.popup_padding - 1
                    if ref_right > ref_left:
                        _alpha_line(
                            pygame_module,
                            surface,
                            _SEPARATOR,
                            (ref_left, separator.centery),
                            (ref_right, separator.centery),
                        )
            row_top += sep_h
            continue

        row = _WideRect(
            popup.left + inset_x,
            row_top,
            max(0, popup.width - 2 * inset_x),
            row_h,
        )
        visible_row = _bounded_pygame_rect(
            pygame_module,
            row,
            visible_popup,
        )
        identity = _identity(region, entry.control_id)
        effectively_enabled = menu_enabled and bool(
            entry.state & ControlState.ENABLED
        )
        fill = _control_surface(
            identity,
            entry.state,
            effectively_enabled=effectively_enabled,
            hovered=hovered,
            pressed=pressed,
        )
        if fill is None and effectively_enabled:
            fill = _ROW_IDLE
        console_active = console and effectively_enabled and (
            bool(entry.state & ControlState.SELECTED)
            or _matches(identity, hovered)
            or _matches(identity, pressed)
        )
        print_active = is_print and effectively_enabled and (
            bool(entry.state & ControlState.SELECTED)
            or _matches(identity, hovered)
            or _matches(identity, pressed)
        )
        if console:
            if console_active:
                paint_channel(
                    pygame_module,
                    surface,
                    row,
                    accent_triad.accent,
                    radius=min(row.height // 2, 20),
                )
        elif is_print:
            if print_active and visible_row.width > 0 and visible_row.height > 0:
                surface.fill(appearance.border, visible_row)
        elif appearance.flowing:
            if effectively_enabled and (entry.state & ControlState.SELECTED
                    or _matches(identity, hovered) or _matches(identity, pressed)):
                _flow_pill(pygame_module, surface, row, appearance, selected=True,
                           radius=_flow_text_radius(metrics.popup_padding))
        else:
            if fill is not None:
                _rounded_rect(
                    pygame_module,
                    surface,
                    row,
                    fill,
                    radius=max(2, metrics.corner_radius - 1),
                )
        if console:
            text_color = (
                appearance.surface if console_active
                else appearance.text if effectively_enabled
                else appearance.disabled_text
            )
            shortcut_color = (
                appearance.surface if console_active
                else appearance.muted_text if effectively_enabled
                else appearance.disabled_text
            )
            check_color = (
                appearance.surface if console_active
                else accent_triad.accent if effectively_enabled
                else appearance.disabled_text
            )
        elif is_print:
            text_color = (
                appearance.surface if print_active
                else appearance.text if effectively_enabled
                else appearance.disabled_text
            )
            shortcut_color = (
                appearance.surface if print_active
                else appearance.muted_text if effectively_enabled
                else appearance.disabled_text
            )
            check_color = (
                appearance.surface if print_active
                else appearance.border if effectively_enabled
                else appearance.disabled_text
            )
        else:
            text_color = _TEXT if effectively_enabled else _DISABLED_TEXT
            shortcut_color = _MUTED_TEXT if effectively_enabled else _DISABLED_TEXT
            check_color = (
                (appearance.accent if appearance.flowing else _ACCENT)
                if effectively_enabled else _DISABLED_TEXT
            )
        active_label_font = (
            item_strong if (console_active or print_active) else item_font
        )
        prior_clip = surface.get_clip()
        try:
            surface.set_clip(visible_row)
            if console:
                label_left = row.left + pad_x
                _paint_text(
                    pygame_module,
                    surface,
                    active_label_font,
                    entry.label,
                    text_color,
                    left=label_left,
                    center_y=row.centery,
                )
                if entry.state & ControlState.CHECKED:
                    chk_sz = max(10, min(14, row.height // 3))
                    _draw_checkmark(
                        pygame_module,
                        surface,
                        row,
                        metrics,
                        check_color,
                        left_override=row.right - pad_x - chk_sz,
                        size_override=chk_sz,
                    )
                elif entry.shortcut:
                    _paint_text(
                        pygame_module,
                        surface,
                        shortcut_font,
                        entry.shortcut,
                        shortcut_color,
                        right=row.right - pad_x,
                        center_y=row.centery,
                    )
            elif is_print:
                if entry.state & ControlState.CHECKED:
                    chk_sz = max(10, min(14, row.height // 3))
                    _draw_checkmark(
                        pygame_module,
                        surface,
                        row,
                        metrics,
                        check_color,
                        left_override=row.left + pad_x + max(0, (check_col - chk_sz) // 2),
                        size_override=chk_sz,
                    )
                _paint_text(
                    pygame_module,
                    surface,
                    active_label_font,
                    entry.label,
                    text_color,
                    left=row.left + pad_x + check_col + metrics.gap,
                    center_y=row.centery,
                )
                if entry.shortcut:
                    _paint_text(
                        pygame_module,
                        surface,
                        shortcut_font,
                        entry.shortcut,
                        shortcut_color,
                        right=row.right - pad_x,
                        center_y=row.centery,
                    )
            else:
                if entry.state & ControlState.CHECKED:
                    _draw_checkmark(
                        pygame_module,
                        surface,
                        row,
                        metrics,
                        check_color,
                    )
                _paint_text(
                    pygame_module,
                    surface,
                    item_font,
                    entry.label,
                    text_color,
                    left=(
                        row.left
                        + metrics.popup_padding
                        + metrics.check_column
                        + metrics.gap
                    ),
                    center_y=row.centery,
                )
                _paint_text(
                    pygame_module,
                    surface,
                    shortcut_font,
                    entry.shortcut,
                    shortcut_color,
                    right=row.right - metrics.popup_padding,
                    center_y=row.centery,
                )
        finally:
            surface.set_clip(prior_clip)
        if effectively_enabled and visible_row.width > 0 and visible_row.height > 0:
            entries.append(
                ControlHitTarget(
                    identity,
                    ControlKind.MENU_ITEM,
                    _pixel_rect(visible_row),
                )
            )
        row_top += row_h
    return entries


def _paint_menu_bar(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: MenuBarDraw,
    cell_width: int,
    cell_height: int,
    *,
    hovered: ControlIdentity | None,
    pressed: ControlIdentity | None,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    pane_header: PaneHeaderInfo | None = None,
    typography: LookTypography | None = None,
) -> tuple[list[HitMapEntry], list[_MenuPopup]]:
    anchor = _bounds_rect(
        pygame_module,
        region_rect,
        draw.bounds,
        cell_width,
        cell_height,
    )
    viewport = _region_viewport(
        pygame_module,
        surface,
        region,
        region_rect,
    )
    visible_anchor = _bounded_pygame_rect(pygame_module, anchor, viewport)
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return [], []

    console = appearance.is_console
    is_print = appearance.is_print
    menu_font = typography.menu if typography is not None else font
    menu_strong = typography.body_strong if typography is not None else menu_font
    title_font = typography.title if typography is not None else font
    metrics = _menu_metrics(menu_font, cell_width, cell_height)
    accent_triad = pane_accent or appearance.pane_accent(0)
    console_tracking = max(1, _font_height(menu_font, cell_height) // 9) if console else 0
    menu_top_cell = region.clip_y if region.clipped else 0
    inline_header = (
        pane_header is not None
        and bool(pane_header.title)
        and not pane_header.has_top_inset
        and draw.bounds.cell_y == menu_top_cell
        and anchor.height >= 16
    )
    root_enabled = bool(draw.state & ControlState.ENABLED)
    targets: list[HitMapEntry] = [
        ControlSurface(
            region.owner_id,
            region.owner_generation,
            draw.control_id,
            _pixel_rect(visible_anchor),
        )
    ]
    popups: list[_MenuPopup] = []
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(viewport)
        if console:
            surface.fill(appearance.surface, visible_anchor)
            if inline_header and pane_header is not None and pane_header.has_left_rail:
                cap_top = anchor.top + 1
                cap_h = 8
                bar_y = cap_top + (cap_h - 2) // 2
                cap_w = min(64, max(32, anchor.width // 7))
                top_line_right = anchor.right - max(0, cap_w // 2)
                glow_line = _clipped_python_rect(
                    pygame_module,
                    anchor.left,
                    bar_y + 2,
                    top_line_right,
                    bar_y + 4,
                    visible_anchor,
                )
                if glow_line is not None:
                    surface.fill(blend_rgb(accent_triad.accent, appearance.surface, 0.18), glow_line)
                top_line = _clipped_python_rect(
                    pygame_module,
                    anchor.left,
                    bar_y,
                    top_line_right,
                    bar_y + 2,
                    visible_anchor,
                )
                if top_line is not None:
                    surface.fill(accent_triad.accent, top_line)
                cap_rect = _WideRect(
                    max(anchor.left, anchor.right - cap_w),
                    cap_top,
                    min(cap_w, anchor.width),
                    cap_h,
                )
                if cap_rect.width >= 6:
                    paint_channel(
                        pygame_module,
                        surface,
                        cap_rect,
                        accent_triad.accent,
                        radius=cap_rect.height // 2,
                    )
        elif is_print:
            surface.fill(appearance.surface, visible_anchor)
            rule_h = 2 if anchor.height >= 10 else 1
            rule = _clipped_python_rect(
                pygame_module,
                anchor.left,
                anchor.bottom - rule_h,
                anchor.right,
                anchor.bottom,
                visible_anchor,
            )
            if rule is not None:
                surface.fill(appearance.border, rule)
        else:
            surface.fill(appearance.channel if appearance.flowing else (27, 35, 47), visible_anchor)

        console_top_pad = 9 if (console and inline_header and anchor.height >= 26) else 0
        title_height = (
            max(1, anchor.height - (2 if anchor.height >= 10 else 1))
            if is_print
            else max(1, anchor.height - console_top_pad) if console
            else min(anchor.height, metrics.title_height)
        )
        title_top = (
            anchor.top if is_print
            else (anchor.top + console_top_pad) if console
            else anchor.top + (anchor.height - title_height) // 2
        )
        title_left = anchor.left + (0 if (console or is_print) else metrics.gap)
        surface.set_clip(visible_anchor)
        menu_pad_x = max(metrics.horizontal_padding, 10) if console else (
            max(metrics.horizontal_padding, 11) if is_print else metrics.horizontal_padding
        )
        menu_track = console_tracking
        title_menu = (
            inline_header and bool(draw.menus) and draw.menus[0].label == pane_header.title
        )
        if inline_header and pane_header is not None and not title_menu:
            # Reserve menu targets before allocating decorative title space.
            if not console:
                labels = sum(_text_width(menu_font, m.label) for m in draw.menus)
                gap_width = 0 if is_print else metrics.gap * max(0, len(draw.menus) - 1)
                title_w = _text_width(title_font, pane_header.title)
                budget = anchor.width - labels - gap_width - (38 if is_print else 26)
                sides = max(1, 2 * len(draw.menus))
                menu_pad_x = max(3, min(menu_pad_x, (budget - title_w) // sides))
                title_room = budget - sides * menu_pad_x
            if is_print and title_room >= title_w:
                hdr_pad = max(14, cell_width + 6)
                max_hdr = title_w + 2 * hdr_pad
                use_bold = typography is None and callable(getattr(title_font, "set_bold", None))
                prior_bold = title_font.get_bold() if use_bold else False
                if use_bold:
                    title_font.set_bold(True)
                try:
                    lbl_w = _bounded_text_width(
                        title_font, pane_header.title, max(1, max_hdr - 2 * hdr_pad), max(1, cell_width * 4)
                    )
                    block_w = min(max_hdr, lbl_w + 2 * hdr_pad)
                    block_rect = _clipped_python_rect(
                        pygame_module,
                        anchor.left,
                        title_top,
                        anchor.left + block_w,
                        title_top + title_height,
                        visible_anchor,
                    )
                    if block_rect is not None:
                        surface.fill(appearance.border, block_rect)
                    hdr_box = _WideRect(
                        anchor.left + hdr_pad,
                        title_top,
                        max(1, block_w - 2 * hdr_pad),
                        title_height,
                    )
                    hdr_clip = _bounded_pygame_rect(pygame_module, hdr_box, visible_anchor)
                    if hdr_clip.width > 0 and hdr_clip.height > 0:
                        _paint_bounded_text(
                            pygame_module,
                            surface,
                            title_font,
                            pane_header.title,
                            appearance.surface,
                            hdr_clip,
                            left=hdr_box.left,
                            right=hdr_box.right,
                            top=hdr_box.top,
                            bottom=hdr_box.bottom,
                            tab_advance=max(1, cell_width * 4),
                        )
                    title_left = anchor.left + block_w + 6
                finally:
                    if use_bold:
                        title_font.set_bold(prior_bold)
            elif console:
                hdr_left = anchor.left + 6
                title_fh = _font_height(title_font, cell_height)
                hdr_track = max(3, int(round(title_fh * 0.22)))
                hdr_gap = 14
                # Fit both the wide-tracked title and every menu item cleanly
                # inside anchor.width without clipping the rightmost menu.
                def _console_menus_width(px: int, trk: int) -> int:
                    total = 0
                    for m in draw.menus:
                        total += tracked_text_width(menu_font, m.label, trk) + 2 * px + 2
                    return max(0, total - 2)

                avail_total = max(0, anchor.right - hdr_left - 4)
                natural_w = tracked_text_width(title_font, pane_header.title, hdr_track, bold=False)
                menus_w = _console_menus_width(menu_pad_x, menu_track)
                while natural_w + hdr_gap + menus_w > avail_total and hdr_track > 1:
                    hdr_track -= 1
                    natural_w = tracked_text_width(title_font, pane_header.title, hdr_track, bold=False)
                while natural_w + hdr_gap + menus_w > avail_total and menu_pad_x > 6:
                    menu_pad_x -= 1
                    menus_w = _console_menus_width(menu_pad_x, menu_track)
                if natural_w + hdr_gap + menus_w > avail_total and menu_track > 0:
                    menu_track = 0
                    menus_w = _console_menus_width(menu_pad_x, menu_track)
                if natural_w + hdr_gap + menus_w > avail_total:
                    hdr_gap = 8
                max_hdr = max(0, avail_total - menus_w - hdr_gap)
                if natural_w > max_hdr:
                    title_font = menu_strong
                    hdr_track = 1
                    natural_w = tracked_text_width(title_font, pane_header.title, hdr_track)
                if natural_w > max_hdr:
                    hdr_track = 0
                    natural_w = tracked_text_width(title_font, pane_header.title, hdr_track)
                if natural_w > max_hdr:
                    max_hdr = hdr_gap = 0
                hdr_right = min(hdr_left + max_hdr, hdr_left + natural_w + 4)
                hdr_end = paint_tracked_text(
                    pygame_module,
                    surface,
                    title_font,
                    pane_header.title,
                    accent_triad.accent,
                    left=hdr_left,
                    right=hdr_right,
                    center_y=title_top + title_height // 2,
                    clip=visible_anchor,
                    tracking=hdr_track,
                    uppercase=True,
                    bold=False,
                )
                title_left = min(hdr_left + max_hdr, hdr_end) + hdr_gap
            elif title_room >= title_w:
                title_left = anchor.left + 10
                _paint_text(
                    pygame_module, surface, title_font, pane_header.title,
                    (appearance.accent if appearance.flowing else appearance.info)
                    if pane_header.focused else appearance.text,
                    left=title_left, center_y=anchor.centery,
                )
                title_left += title_w + 14
        for menu in draw.menus:
            is_app_menu = title_menu and menu is draw.menus[0]
            face = title_font if is_app_menu and not console else menu_font
            pad_x = menu_pad_x
            if console:
                label_w = tracked_text_width(menu_font, menu.label, menu_track)
            else:
                label_w = _text_width(face, menu.label)
            title_width = label_w + 2 * pad_x
            title = _WideRect(
                title_left,
                title_top,
                title_width,
                title_height,
            )
            visible_title = _bounded_pygame_rect(
                pygame_module,
                title,
                visible_anchor,
            )
            identity = _identity(region, menu.control_id)
            effectively_enabled = root_enabled and bool(
                menu.state & ControlState.ENABLED
            )
            is_open = bool(menu.state & ControlState.OPEN)
            is_pressed = effectively_enabled and _matches(identity, pressed)
            is_hovered = effectively_enabled and _matches(identity, hovered)
            is_hot = effectively_enabled and (is_open or is_hovered or is_pressed)
            print_inverted = is_print and effectively_enabled and (is_open or is_pressed or is_app_menu)
            fill = _control_surface(
                identity,
                menu.state,
                effectively_enabled=effectively_enabled,
                hovered=hovered,
                pressed=pressed,
            )
            if fill is None and effectively_enabled:
                fill = _TITLE_IDLE
            if console:
                if is_hot and visible_title.width > 0 and visible_title.height > 0:
                    bar_rect = _clipped_python_rect(
                        pygame_module,
                        title.left + max(2, pad_x // 2),
                        title.bottom - 2,
                        title.right - max(2, pad_x // 2),
                        title.bottom,
                        visible_title,
                    )
                    if bar_rect is not None:
                        surface.fill(accent_triad.accent, bar_rect)
            elif is_print:
                if visible_title.width > 0 and visible_title.height > 0:
                    if print_inverted:
                        surface.fill(appearance.border, visible_title)
                    elif is_hovered:
                        surface.fill(appearance.channel, visible_title)
            elif appearance.flowing:
                material, radius = _flow_button_material(title, metrics)
                if is_hot:
                    _flow_pill(pygame_module, surface, material, appearance, selected=True,
                               radius=radius)
            else:
                if is_hot and fill is not None:
                    _rounded_rect(
                        pygame_module,
                        surface,
                        title,
                        fill,
                        radius=max(2, metrics.corner_radius - 1),
                    )
            if (
                is_open
                and visible_title.width > 0
                and visible_title.height > 0
            ):
                if not console and not is_print:
                    accent_y = (material.bottom if appearance.flowing else title.bottom) - 1
                    _alpha_line(
                        pygame_module,
                        surface,
                        appearance.accent if appearance.flowing else _ACCENT,
                        (title.left + metrics.horizontal_padding, accent_y),
                        (title.right - metrics.horizontal_padding - 1, accent_y),
                        width=max(1, metrics.font_height // 10),
                    )
                popups.append(
                    _MenuPopup(anchor, viewport, menu, title, metrics, root_enabled)
                )
            if console:
                text_color = (
                    accent_triad.bright if is_hot
                    else appearance.secondary_text if effectively_enabled
                    else appearance.disabled_text
                )
            elif is_print:
                text_color = (
                    appearance.surface if print_inverted
                    else appearance.text if effectively_enabled
                    else appearance.disabled_text
                )
            else:
                text_color = _TEXT if effectively_enabled else _DISABLED_TEXT
            if is_app_menu and effectively_enabled and not is_hot and not is_print:
                if console:
                    text_color = accent_triad.accent
                elif pane_header.focused:
                    text_color = appearance.accent if appearance.flowing else appearance.info
                else:
                    text_color = appearance.text
            if visible_title.width > 0 and visible_title.height > 0:
                text_clip = surface.get_clip()
                try:
                    surface.set_clip(visible_title)
                    if console:
                        paint_tracked_text(
                            pygame_module,
                            surface,
                            menu_font,
                            menu.label,
                            text_color,
                            left=title.left + pad_x,
                            right=title.right - pad_x,
                            center_y=title.centery,
                            clip=visible_title,
                            tracking=menu_track,
                            uppercase=True,
                            bold=is_open,
                        )
                    else:
                        _paint_text(
                            pygame_module,
                            surface,
                            menu_strong if print_inverted and not is_app_menu else face,
                            menu.label,
                            text_color,
                            left=title.left + pad_x,
                            center_y=title.centery,
                        )
                finally:
                    surface.set_clip(text_clip)
                if effectively_enabled:
                    targets.append(
                        ControlHitTarget(
                            identity,
                            ControlKind.MENU,
                            _pixel_rect(visible_title),
                        )
                    )
            title_left = title.right + (0 if is_print else (2 if console else metrics.gap))

    finally:
        surface.set_clip(prior_clip)
    return targets, popups


def _text_root_entries(
    region,
    draw,
    anchor,
    visible_anchor,
    *,
    text_left: int | None = None,
    text_width: int | None = None,
) -> list[HitMapEntry]:
    """Return one painted text root's hit entry from its exact paint geometry.

    An enabled root becomes a text target carrying the layout it was painted
    with; a disabled one still blocks lower controls and raw pointer input.
    """

    rect = _pixel_rect(visible_anchor)
    if not draw.state & ControlState.ENABLED:
        return [
            ControlSurface(
                region.owner_id,
                region.owner_generation,
                draw.control_id,
                rect,
            )
        ]
    content = draw.content
    layout = {
        "anchor_left": anchor.left if text_left is None else text_left,
        "anchor_top": anchor.top,
        "anchor_width": anchor.width if text_width is None else text_width,
        "anchor_height": anchor.height,
        "content_revision": content.content_revision,
        "viewport_row": content.viewport_row,
        "viewport_column": content.viewport_column,
        "viewport_rows": content.viewport_rows,
        "viewport_columns": content.viewport_columns,
    }
    identity = _identity(region, draw.control_id)
    if isinstance(draw, TextAreaDraw):
        return [
            TextHitTarget(
                identity,
                ControlKind.TEXT_AREA,
                rect,
                rows=tuple(
                    (item.row, item.item_key, item.text)
                    for item in content.items
                ),
                direction=content.direction,
                links=tuple(
                    (item.item_key, run.start, run.end)
                    for item in content.items
                    for run in item.runs
                    if run.meaning is TextStyle.LINK
                ),
                read_only=bool(content.flags & SemanticContentFlag.READ_ONLY),
                **layout,
            )
        ]
    row_end = content.viewport_row + content.viewport_rows
    column_end = content.viewport_column + content.viewport_columns
    return [
        TextHitTarget(
            identity,
            ControlKind.TEXT_GRID,
            rect,
            cells=tuple(
                (
                    item.row,
                    item.column,
                    item.row_span,
                    item.column_span,
                    item.item_key,
                    item.role in GRID_DATA_ROLES
                    and not item.state & SemanticTextState.UNAVAILABLE,
                )
                for item in content.items
                if item.row + item.row_span > content.viewport_row
                and item.row < row_end
                and item.column + item.column_span > content.viewport_column
                and item.column < column_end
            ),
            **layout,
        )
    ]


def _text_area_shift(layout, column_start: int, columns: int) -> int:
    """The viewport slot of a laid-out row's visual column 0.

    SEMANTIC-CONTENT-1: an LTR row starts at the viewport's left edge, with
    its column origin counted in cells from the left; an RTL row is
    mirrored, starting at the right edge with the origin counted from the
    right.
    """

    if layout.rtl:
        return columns - layout.width + column_start
    return -column_start


def _paint_cluster(
    pygame_module,
    surface,
    font,
    text: str,
    color,
    clip,
    *,
    left: int,
    top: int,
    bottom: int,
    bold: bool = False,
    italic: bool = False,
) -> None:
    """Paint one character's display scalars as one glyph cluster from
    LEFT, centred between TOP and BOTTOM and clipped to CLIP, in the bold
    or italic face when asked."""

    styled = (
        (bold or italic)
        and callable(getattr(font, "set_bold", None))
        and callable(getattr(font, "set_italic", None))
    )
    if styled:
        prior = font.get_bold(), font.get_italic()
        font.set_bold(bold)
        font.set_italic(italic)
    try:
        glyph, has_ink, _width, height = _glyph_raster(
            pygame_module, font, text, color, 0xFF
        )
    finally:
        if styled:
            font.set_bold(prior[0])
            font.set_italic(prior[1])
    if has_ink:
        glyph_top = top + (bottom - top) // 2 - height // 2
        _blit_bounded_surface(pygame_module, surface, glyph, left, glyph_top, clip)


def _paint_text_area(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: TextAreaDraw,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> list[HitMapEntry]:
    """Paint one exact logical text viewport with persistent selection state.

    Each row is one paragraph in the content's direction, laid out by the
    shared text rules (APT-1-TEXT Sections 3 to 8): its characters take
    their cells in visual order, a right-to-left row is mirrored, and a
    selection covers exactly the characters between its endpoints, whose
    cells need not be contiguous.  A character takes the reference theme's
    look for the meaning of the style run over its first scalar.
    """

    anchor, visible_anchor = _semantic_root_rects(
        pygame_module,
        surface,
        region,
        region_rect,
        draw.bounds,
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    content = draw.content
    row_start = content.viewport_row
    row_end = row_start + content.viewport_rows
    column_start = content.viewport_column
    columns = content.viewport_columns
    visible_items = []
    primary_item = None
    anchor_item = None
    for item in content.items:
        if item.item_key == content.primary_key:
            primary_item = item
        if item.item_key == content.anchor_key:
            anchor_item = item
        if row_start <= item.row < row_end:
            visible_items.append(item)

    selection = None
    if anchor_item is not None and primary_item is not None:
        endpoint_a = (anchor_item.row, content.anchor_offset)
        endpoint_b = (primary_item.row, content.primary_offset)
        if endpoint_a != endpoint_b:
            selection = tuple(sorted((endpoint_a, endpoint_b)))

    gutter_right = (
        min(
            _partition_edge(
                anchor.left,
                anchor.width,
                content.gutter_cols,
                draw.bounds.cell_cols,
            ),
            anchor.right - 1,
        )
        if content.gutter_cols
        else anchor.left
    )
    text_left = gutter_right
    text_width = max(1, anchor.right - text_left)
    has_gutter = content.gutter_cols > 0 and text_left > anchor.left

    def row_edges(row: int) -> tuple[int, int]:
        relative_row = row - row_start
        return (
            _partition_edge(anchor.top, anchor.height, relative_row, content.viewport_rows),
            _partition_edge(anchor.top, anchor.height, relative_row + 1, content.viewport_rows),
        )

    def slot_edge(slot: int) -> int:
        return _partition_edge(text_left, text_width, slot, columns)

    enabled = bool(draw.state & ControlState.ENABLED)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    text_theme = (
        console_text_theme(appearance, accent_triad, TextLook)
        if console
        else print_text_theme(appearance, TextLook) if is_print
        else REFERENCE_TEXT_THEME
    )
    text_color = (
        (appearance.text if enabled else appearance.disabled_text)
        if (console or is_print)
        else (_TEXT if enabled else _DISABLED_TEXT)
    )
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        if console or is_print:
            surface.fill(appearance.surface, visible_anchor)
        elif appearance.flowing:
            _flow_root(pygame_module, surface, anchor, appearance, radius=0,
                       selected=bool(draw.state & ControlState.SELECTED))
        else:
            surface.fill(_COLLECTION_SURFACE, visible_anchor)
        if has_gutter:
            inset = 1 if appearance.flowing else 0
            gutter_rect = _clipped_python_rect(
                pygame_module,
                anchor.left + inset,
                anchor.top + inset,
                text_left,
                anchor.bottom - inset,
                visible_anchor,
            )
            if gutter_rect is not None:
                surface.fill(
                    appearance.surface if (console or is_print)
                    else (appearance.channel if appearance.flowing else _GRID_UNAVAILABLE),
                    gutter_rect,
                )
            if not console and not is_print:
                rule_rect = _clipped_python_rect(
                    pygame_module,
                    text_left - 1,
                    anchor.top + inset,
                    text_left,
                    anchor.bottom - inset,
                    visible_anchor,
                )
                if rule_rect is not None:
                    surface.fill(
                        appearance.border if appearance.flowing else _COLLECTION_BORDER,
                        rule_rect,
                    )
        for item in visible_items:
            row_top, row_bottom = row_edges(item.row)
            if _clipped_python_rect(
                pygame_module, anchor.left, row_top, anchor.right, row_bottom, visible_anchor
            ) is None:
                continue
            if has_gutter:
                gutter_pad = max(2, min(6, (text_left - anchor.left) // 6))
                gutter_text_right = text_left - 1 - gutter_pad
                gutter_clip = _clipped_python_rect(
                    pygame_module,
                    anchor.left,
                    row_top,
                    max(anchor.left, text_left - 1),
                    row_bottom,
                    visible_anchor,
                )
                if gutter_clip is not None and gutter_text_right > anchor.left:
                    line_label = str(item.row + 1)
                    is_primary_row = primary_item is not None and primary_item.row == item.row
                    gutter_color = (
                        (appearance.disabled_text if (console or is_print) else _DISABLED_TEXT)
                        if not enabled
                        else (
                            (
                                accent_triad.accent if console
                                else appearance.text if is_print
                                else (appearance.accent if appearance.flowing else _ACCENT[:3])
                            )
                            if is_primary_row
                            else (appearance.muted_text if (console or is_print) else _MUTED_TEXT)
                        )
                    )
                    label_width = _bounded_text_width(
                        font,
                        line_label,
                        gutter_text_right - anchor.left,
                        1,
                        text_rules.DIRECTION_LTR,
                    )
                    _paint_bounded_text(
                        pygame_module,
                        surface,
                        font,
                        line_label,
                        gutter_color,
                        gutter_clip,
                        left=max(anchor.left, gutter_text_right - label_width),
                        right=gutter_text_right,
                        top=row_top,
                        bottom=row_bottom,
                        tab_advance=1,
                        direction=text_rules.DIRECTION_LTR,
                    )
            layout = text_rules.cached_row(item.text, content.direction, True)
            shift = _text_area_shift(layout, column_start, columns)
            selected = None
            if selection is not None:
                (first_row, first_offset), (last_row, last_offset) = selection
                if first_row <= item.row <= last_row:
                    low = first_offset if item.row == first_row else 0
                    high = last_offset if item.row == last_row else layout.length
                    if low < high:
                        selected = (low, high)
            for placed in layout.characters:
                first = placed.column + shift
                last = first + placed.width
                if last <= 0 or first >= columns:
                    continue
                left = slot_edge(max(first, 0))
                right = slot_edge(min(last, columns))
                if selected is not None and selected[0] <= placed.start < selected[1]:
                    selected_rect = _clipped_python_rect(
                        pygame_module, left, row_top, right, row_bottom, visible_anchor
                    )
                    if selected_rect is not None:
                        sel_fill = (
                            blend_rgb(accent_triad.accent, appearance.surface, 0.24)
                            if console
                            else print_selection_tint(appearance) if is_print
                            else (appearance.selection if appearance.flowing else _TEXT_SELECTION)
                        )
                        surface.fill(sel_fill, selected_rect)
                # A character the viewport edge cuts is not drawn, and a tab
                # is a renderer-owned blank (APT-1-TEXT Section 6).
                if first < 0 or last > columns or placed.text == "\t":
                    continue
                glyph_clip = _clipped_python_rect(
                    pygame_module, left, row_top, right, row_bottom, visible_anchor
                )
                if glyph_clip is not None:
                    look = None
                    if item.runs:
                        meaning = item.meaning_at(placed.start)
                        if meaning is not None:
                            look = text_theme.get(meaning)
                    color = text_color
                    if look is not None and look.color is not None and enabled:
                        color = look.color
                    _paint_cluster(
                        pygame_module,
                        surface,
                        font,
                        placed.text,
                        color,
                        glyph_clip,
                        left=left,
                        top=row_top,
                        bottom=row_bottom,
                        bold=look is not None and look.bold,
                        italic=look is not None and look.italic,
                    )
                    if look is not None and look.underline is not None:
                        underline = _clipped_python_rect(
                            pygame_module,
                            left,
                            row_bottom - 2,
                            right,
                            row_bottom - 1,
                            glyph_clip,
                        )
                        if underline is not None:
                            surface.fill(
                                look.underline if enabled else (appearance.disabled_text if (console or is_print) else _DISABLED_TEXT),
                                underline,
                            )

        surface.set_clip(visible_anchor)
        if not appearance.flowing and not console and not is_print:
            _paint_clipped_border(
                pygame_module,
                surface,
                _ACCENT[:3]
                if draw.state & ControlState.SELECTED
                else _COLLECTION_BORDER,
                left=anchor.left,
                top=anchor.top,
                right=anchor.right,
                bottom=anchor.bottom,
                width=1,
                clip=visible_anchor,
            )
        show_caret = (
            primary_item is not None
            and row_start <= primary_item.row < row_end
            and (
                bool(draw.state & ControlState.SELECTED)
                if (console or is_print)
                else True
            )
        )
        if show_caret:
            # APT-1-TEXT Section 9.2: the caret stands at its character's
            # leading edge, the left at an even level and the right at an odd
            # one; at the row's end, just past the content on its end side.
            layout = text_rules.cached_row(primary_item.text, content.direction, True)
            shift = _text_area_shift(layout, column_start, columns)
            placed = layout.caret_character(content.primary_offset)
            if placed is None:
                edge = (0 if layout.rtl else layout.width) + shift
            elif placed.level & 1:
                edge = placed.column + placed.width + shift
            else:
                edge = placed.column + shift
            if 0 <= edge <= columns:
                row_top, row_bottom = row_edges(primary_item.row)
                caret_w = 2 if (console or is_print) else 1
                caret_x = min(slot_edge(edge), anchor.right - caret_w)
                caret = _clipped_python_rect(
                    pygame_module,
                    caret_x,
                    row_top + (1 if row_bottom - row_top > 2 else 0),
                    caret_x + caret_w,
                    row_bottom - (1 if row_bottom - row_top > 2 else 0),
                    visible_anchor,
                )
                if caret is not None:
                    caret_color = (
                        accent_triad.accent if console
                        else appearance.border if is_print
                        else (appearance.accent if appearance.flowing else _ACCENT[:3])
                    )
                    surface.fill(
                        caret_color if enabled else (appearance.disabled_text if (console or is_print) else _DISABLED_TEXT),
                        caret,
                    )
        focused = bool(draw.state & ControlState.SELECTED)
        cell_w = max(1, region_rect.width // region.logical_cols)
        cell_h = max(1, region_rect.height // region.logical_rows)
        if content.rows > content.viewport_rows and not _has_adjacent_scrollbar(
            region, draw.bounds, ChromeOrientation.VERTICAL
        ):
            _paint_inline_scrollbar(
                pygame_module, surface, anchor, visible_anchor,
                orientation=ChromeOrientation.VERTICAL,
                total=content.rows, offset=content.viewport_row,
                visible=content.viewport_rows, focused=focused,
                cell_w=cell_w, cell_h=cell_h, appearance=appearance,
                pane_accent=pane_accent,
            )
        if content.columns > content.viewport_columns and not _has_adjacent_scrollbar(
            region, draw.bounds, ChromeOrientation.HORIZONTAL
        ):
            _paint_inline_scrollbar(
                pygame_module, surface, anchor, visible_anchor,
                orientation=ChromeOrientation.HORIZONTAL,
                total=content.columns, offset=content.viewport_column,
                visible=content.viewport_columns, focused=focused,
                cell_w=cell_w, cell_h=cell_h, appearance=appearance,
                pane_accent=pane_accent,
            )
    finally:
        surface.set_clip(prior_clip)
    return _text_root_entries(
        region,
        draw,
        anchor,
        visible_anchor,
        text_left=text_left,
        text_width=text_width,
    )


def _paint_text_grid(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: TextGridDraw,
    cell_width: int,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    typography: LookTypography | None = None,
) -> list[HitMapEntry]:
    """Paint logical grid spans directly, without materializing a cell matrix."""

    anchor, visible_anchor = _semantic_root_rects(
        pygame_module,
        surface,
        region,
        region_rect,
        draw.bounds,
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    content = draw.content
    row_start = content.viewport_row
    row_end = row_start + content.viewport_rows
    column_start = content.viewport_column
    column_end = column_start + content.viewport_columns
    enabled = bool(draw.state & ControlState.ENABLED)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    calendar = (console or is_print) and is_calendar_grid(draw)
    padding = max(2, cell_width // 4)
    tab_advance = max(1, cell_width * 4)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        if console or is_print:
            surface.fill(appearance.surface, visible_anchor)
        elif appearance.flowing:
            _flow_root(pygame_module, surface, anchor, appearance, radius=0,
                       selected=bool(draw.state & ControlState.SELECTED))
        else:
            surface.fill(_COLLECTION_SURFACE, visible_anchor)
        for item in content.items:
            item_bottom = item.row + item.row_span
            item_right = item.column + item.column_span
            if (
                item_bottom <= row_start
                or item.row >= row_end
                or item_right <= column_start
                or item.column >= column_end
            ):
                continue
            logical_left = _partition_edge(
                anchor.left,
                anchor.width,
                item.column - column_start,
                content.viewport_columns,
            )
            logical_top = _partition_edge(
                anchor.top,
                anchor.height,
                item.row - row_start,
                content.viewport_rows,
            )
            logical_right = _partition_edge(
                anchor.left,
                anchor.width,
                item_right - column_start,
                content.viewport_columns,
            )
            logical_bottom = _partition_edge(
                anchor.top,
                anchor.height,
                item_bottom - row_start,
                content.viewport_rows,
            )
            visible_item = _clipped_python_rect(
                pygame_module,
                logical_left,
                logical_top,
                logical_right,
                logical_bottom,
                visible_anchor,
            )
            if visible_item is None:
                continue

            primary = item.item_key == content.primary_key
            unavailable = bool(item.state & SemanticTextState.UNAVAILABLE)
            is_current = bool(item.state & SemanticTextState.CURRENT)
            is_header = item.role in (
                SemanticTextRole.ROW_HEADER,
                SemanticTextRole.COLUMN_HEADER,
            )
            item_w = logical_right - logical_left
            item_h = logical_bottom - logical_top

            if console:
                if calendar:
                    if primary and not unavailable:
                        pill_h = max(1, min(item_h - 2, max(16, item_h - 4)))
                        pill_w = max(pill_h, min(item_w - 2, pill_h + 6))
                        pill = _WideRect(
                            logical_left + (item_w - pill_w) // 2,
                            logical_top + (item_h - pill_h) // 2,
                            pill_w,
                            pill_h,
                        )
                        paint_channel(
                            pygame_module, surface, pill, accent_triad.accent,
                            radius=pill.height // 2,
                        )
                    elif is_current and not unavailable:
                        pill_h = max(1, min(item_h - 2, max(16, item_h - 4)))
                        pill_w = max(pill_h, min(item_w - 2, pill_h + 6))
                        pill = _WideRect(
                            logical_left + (item_w - pill_w) // 2,
                            logical_top + (item_h - pill_h) // 2,
                            pill_w,
                            pill_h,
                        )
                        paint_channel(
                            pygame_module, surface, pill, (0, 0, 0, 0),
                            radius=pill.height // 2,
                            border=appearance.warning,
                            border_width=1.5,
                        )
                else:
                    if unavailable:
                        surface.fill(appearance.surface, visible_item)
                    elif primary:
                        surface.fill(
                            blend_rgb(accent_triad.accent, appearance.surface, 0.16),
                            visible_item,
                        )
                    elif is_header:
                        surface.fill(appearance.channel, visible_item)
                    else:
                        surface.fill(appearance.surface, visible_item)
                    _paint_clipped_border(
                        pygame_module,
                        surface,
                        accent_triad.accent if (primary and not unavailable) else appearance.rule,
                        left=logical_left,
                        top=logical_top,
                        right=logical_right,
                        bottom=logical_bottom,
                        width=2 if (primary and not unavailable) else 1,
                        clip=visible_anchor,
                    )
                    if is_current:
                        _paint_clipped_border(
                            pygame_module,
                            surface,
                            appearance.warning,
                            left=logical_left,
                            top=logical_top,
                            right=logical_right,
                            bottom=logical_bottom,
                            width=2,
                            clip=visible_anchor,
                        )
            elif is_print:
                if calendar:
                    if primary and not unavailable:
                        surface.fill(appearance.selection, visible_item)
                    elif is_current and not unavailable:
                        _paint_clipped_border(
                            pygame_module,
                            surface,
                            appearance.warning,
                            left=logical_left + 1,
                            top=logical_top + 1,
                            right=logical_right - 1,
                            bottom=logical_bottom - 1,
                            width=2,
                            clip=visible_anchor,
                        )
                else:
                    if unavailable:
                        surface.fill(appearance.surface, visible_item)
                    elif primary:
                        surface.fill(appearance.selection, visible_item)
                    elif is_header:
                        surface.fill(appearance.channel, visible_item)
                    else:
                        surface.fill(appearance.surface, visible_item)
                    _paint_clipped_border(
                        pygame_module,
                        surface,
                        appearance.border if (primary and not unavailable) else appearance.rule,
                        left=logical_left,
                        top=logical_top,
                        right=logical_right,
                        bottom=logical_bottom,
                        width=2 if (primary and not unavailable) else 1,
                        clip=visible_anchor,
                    )
                    if is_current:
                        _paint_clipped_border(
                            pygame_module,
                            surface,
                            appearance.warning,
                            left=logical_left,
                            top=logical_top,
                            right=logical_right,
                            bottom=logical_bottom,
                            width=2,
                            clip=visible_anchor,
                        )
            elif appearance.flowing:
                item_rect = _WideRect(logical_left, logical_top, item_w, item_h)
                if primary and not unavailable:
                    _flow_pill(pygame_module, surface, item_rect, appearance,
                               selected=True, bright=True, radius=_flow_text_radius(padding))
                else:
                    paint_channel(
                        pygame_module, surface, item_rect,
                        _GRID_UNAVAILABLE if unavailable else appearance.channel
                        if is_header
                        else appearance.surface,
                        radius=min(3, _flow_text_radius(padding)), border=(*appearance.border, 72),
                    )
                if is_current:
                    paint_channel(pygame_module, surface, item_rect, (0, 0, 0, 0),
                                  radius=_flow_text_radius(padding), border=appearance.accent)
            else:
                if unavailable:
                    fill = _GRID_UNAVAILABLE
                elif primary:
                    fill = _GRID_PRIMARY
                elif is_header:
                    fill = _GRID_HEADER
                else:
                    fill = _GRID_CELL
                surface.fill(fill, visible_item)
                _paint_clipped_border(
                    pygame_module,
                    surface,
                    _COLLECTION_BORDER,
                    left=logical_left,
                    top=logical_top,
                    right=logical_right,
                    bottom=logical_bottom,
                    width=1,
                    clip=visible_anchor,
                )
                if primary and unavailable:
                    _paint_clipped_border(
                        pygame_module,
                        surface,
                        _MUTED_TEXT,
                        left=logical_left,
                        top=logical_top,
                        right=logical_right,
                        bottom=logical_bottom,
                        width=2,
                        clip=visible_anchor,
                    )
                if is_current:
                    _paint_clipped_border(
                        pygame_module,
                        surface,
                        _ACCENT[:3],
                        left=logical_left,
                        top=logical_top,
                        right=logical_right,
                        bottom=logical_bottom,
                        width=2,
                        clip=visible_anchor,
                    )

            if console:
                if not enabled or unavailable:
                    text_color = appearance.muted_text if calendar else appearance.disabled_text
                elif calendar and primary:
                    text_color = appearance.surface
                elif calendar and is_current:
                    text_color = appearance.warning
                elif calendar and item.role is SemanticTextRole.ROW_HEADER:
                    text_color = accent_triad.bright
                elif calendar and item.role is SemanticTextRole.COLUMN_HEADER:
                    text_color = appearance.muted_text
                else:
                    text_color = console_grid_role_color(item.role, appearance, accent_triad)
            elif is_print:
                if not enabled or unavailable:
                    text_color = appearance.muted_text if calendar else appearance.disabled_text
                elif primary:
                    text_color = appearance.surface
                elif calendar and item.role is SemanticTextRole.ROW_HEADER:
                    text_color = appearance.text
                elif calendar and item.role is SemanticTextRole.COLUMN_HEADER:
                    text_color = appearance.muted_text
                else:
                    text_color = print_grid_role_color(item.role, appearance)
            else:
                text_color = (
                    _DISABLED_TEXT
                    if not enabled or unavailable
                    else _GRID_ROLE_TEXT.get(item.role, _TEXT)
                )
                if appearance.flowing and enabled and primary and not unavailable:
                    text_color = appearance.surface
            text_left = logical_left + padding
            text_right = logical_right - padding
            # Numeric and computed displays use their published role, never
            # parsed text. Other existing cells retain paragraph alignment;
            # an ERROR is explicitly left-aligned in its unchanged slot.
            if calendar and item.role is not SemanticTextRole.ROW_HEADER:
                display_text = (
                    item.text.strip().upper()
                    if console and item.role is SemanticTextRole.COLUMN_HEADER and item.text.isascii()
                    else item.text.strip()
                )
                bold_cell = (is_print or console) and (primary or is_current) and enabled and not unavailable
                if typography is not None and (console or is_print):
                    if item.role is SemanticTextRole.COLUMN_HEADER:
                        cell_font = typography.meta
                    elif bold_cell:
                        cell_font = typography.body_strong
                    else:
                        cell_font = typography.body
                else:
                    cell_font = font
                styled = bold_cell and typography is None and callable(getattr(cell_font, "set_bold", None))
                prior_bold = cell_font.get_bold() if styled else False
                if styled:
                    cell_font.set_bold(True)
                try:
                    width = _bounded_text_width(
                        cell_font, display_text, max(0, text_right - text_left), tab_advance, content.direction
                    )
                    centered_left = logical_left + max(0, (item_w - width) // 2)
                    _paint_bounded_text(
                        pygame_module,
                        surface,
                        cell_font,
                        display_text,
                        text_color,
                        visible_item,
                        left=centered_left,
                        right=min(logical_right, centered_left + width + 2),
                        top=logical_top,
                        bottom=logical_bottom,
                        tab_advance=tab_advance,
                        direction=content.direction,
                    )
                finally:
                    if styled:
                        cell_font.set_bold(prior_bold)
            elif calendar and item.role is SemanticTextRole.ROW_HEADER:
                if console:
                    hdr_font = typography.title if typography is not None else font
                    paint_tracked_text(
                        pygame_module,
                        surface,
                        hdr_font,
                        item.text.strip(),
                        text_color,
                        left=text_left,
                        right=text_right,
                        center_y=(logical_top + logical_bottom) // 2,
                        clip=visible_item,
                        tracking=max(2, cell_width // 4),
                        uppercase=True,
                    )
                else:
                    hdr_font = typography.serif if typography is not None else font
                    styled = typography is None and callable(getattr(hdr_font, "set_bold", None))
                    prior_bold = hdr_font.get_bold() if styled else False
                    if styled:
                        hdr_font.set_bold(True)
                    try:
                        _paint_bounded_text(
                            pygame_module,
                            surface,
                            hdr_font,
                            item.text.strip(),
                            text_color,
                            visible_item,
                            left=text_left,
                            right=text_right,
                            top=logical_top,
                            bottom=logical_bottom,
                            tab_advance=tab_advance,
                            direction=content.direction,
                        )
                    finally:
                        if styled:
                            hdr_font.set_bold(prior_bold)
            else:
                right_aligned = item.role in (
                    SemanticTextRole.NUMBER, SemanticTextRole.FORMULA,
                )
                if item.role is not SemanticTextRole.ERROR and not right_aligned:
                    right_aligned = (
                        not item.text.isascii()
                        or content.direction == text_rules.DIRECTION_RTL
                    ) and text_rules.cached_row(item.text, content.direction, True).rtl
                if right_aligned:
                    text_left = max(
                        text_left,
                        text_right
                        - _bounded_text_width(
                            font,
                            item.text,
                            text_right - text_left,
                            tab_advance,
                            content.direction,
                        ),
                    )
                _paint_bounded_text(
                    pygame_module,
                    surface,
                    font,
                    item.text,
                    text_color,
                    visible_item,
                    left=text_left,
                    right=text_right,
                    top=logical_top,
                    bottom=logical_bottom,
                    tab_advance=tab_advance,
                    direction=content.direction,
                )
            if item.state & SemanticTextState.MARKED:
                is_primary_active = primary and not unavailable
                if console:
                    mark_color = (
                        appearance.disabled_text
                        if not enabled or unavailable
                        else (appearance.surface if (calendar and is_primary_active) else accent_triad.accent)
                    )
                elif is_print:
                    mark_color = (
                        appearance.disabled_text
                        if not enabled or unavailable
                        else (appearance.surface if is_primary_active else appearance.border)
                    )
                else:
                    mark_color = (
                        _DISABLED_TEXT
                        if not enabled or unavailable
                        else (
                            appearance.surface
                            if appearance.flowing and is_primary_active
                            else (appearance.accent if appearance.flowing else _ACCENT[:3])
                        )
                    )
                mark_w = max(8 if calendar else 2, min(14 if calendar else 6, item_w // 3))
                mark_left = (logical_left + logical_right - mark_w) // 2
                mark_bottom = max(logical_top + 2, logical_bottom - (4 if calendar else 2))
                mark_rect = _clipped_python_rect(
                    pygame_module,
                    mark_left,
                    mark_bottom - 2,
                    mark_left + mark_w,
                    mark_bottom,
                    visible_item,
                )
                if mark_rect is not None:
                    surface.fill(mark_color, mark_rect)

        surface.set_clip(visible_anchor)
        if not appearance.flowing and not console and not is_print:
            _paint_clipped_border(
                pygame_module,
                surface,
                _ACCENT[:3]
                if draw.state & ControlState.SELECTED
                else _COLLECTION_BORDER,
                left=anchor.left,
                top=anchor.top,
                right=anchor.right,
                bottom=anchor.bottom,
                width=1,
                clip=visible_anchor,
            )
        focused = bool(draw.state & ControlState.SELECTED)
        cell_h = max(1, region_rect.height // region.logical_rows)
        if content.rows > content.viewport_rows and not _has_adjacent_scrollbar(
            region, draw.bounds, ChromeOrientation.VERTICAL
        ):
            _paint_inline_scrollbar(
                pygame_module, surface, anchor, visible_anchor,
                orientation=ChromeOrientation.VERTICAL,
                total=content.rows, offset=content.viewport_row,
                visible=content.viewport_rows, focused=focused,
                cell_w=max(1, cell_width), cell_h=cell_h, appearance=appearance,
                pane_accent=pane_accent,
            )
        if content.columns > content.viewport_columns and not _has_adjacent_scrollbar(
            region, draw.bounds, ChromeOrientation.HORIZONTAL
        ):
            _paint_inline_scrollbar(
                pygame_module, surface, anchor, visible_anchor,
                orientation=ChromeOrientation.HORIZONTAL,
                total=content.columns, offset=content.viewport_column,
                visible=content.viewport_columns, focused=focused,
                cell_w=max(1, cell_width), cell_h=cell_h, appearance=appearance,
                pane_accent=pane_accent,
            )
    finally:
        surface.set_clip(prior_clip)
    return _text_root_entries(region, draw, anchor, visible_anchor)


# Reference item view layout, in cells: a tree indents two cells a level and
# gives the disclosure mark two; a check box takes two and a gap; fields in
# a row are two cells apart.
_ITEM_INDENT = 2
_ITEM_MARK = 2
_ITEM_CHECK = 3
# A checkable card's first field starts after its box and a space, as its
# narrower width in SEMANTIC-CONTENT-1 leaves room for.
_CARD_CHECK = 4
_ITEM_GAP = 2


def _paint_item_view(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: ItemViewDraw,
    *,
    control_font=None,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    typography: LookTypography | None = None,
) -> list[HitMapEntry]:
    """Paint one item view's viewport, one item per row (a card per item),
    in the monospace font on the root's cell slots (SEMANTIC-CONTENT-1).

    The layout is this renderer's: a tree indents by depth and marks
    expandable items, a table heads its columns and aligns NUMBER fields at
    the end, a list or tree puts later fields at the row's end, and sections
    set their headings in the heading look.  Cards take the exact rows the
    contract gives, the first starting ``viewport_row`` rows above the root:
    field 0 one cell in and later fields three, a WRAP field's lines on
    rows of their own.
    """

    anchor, visible_anchor = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    content = draw.content
    slots = draw.bounds.cell_cols
    rows = draw.bounds.cell_rows
    direction = content.direction
    enabled = bool(draw.state & ControlState.ENABLED)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    text_theme = (
        console_text_theme(appearance, accent_triad, TextLook)
        if console
        else print_text_theme(appearance, TextLook) if is_print
        else REFERENCE_TEXT_THEME
    )
    role = content.role
    shown = content.shown_items()
    header = role is not ItemViewRole.CARDS and any(
        column.label for column in content.columns
    )
    cards = role is ItemViewRole.CARDS
    reference = appearance.look == "reference"
    sections = role is ItemViewRole.SECTIONS
    row_theme = text_theme
    unit_rows = (
        1
        if cards
        else console_item_row_height(content, rows, header, appearance)
    )
    console_dot_rows = (
        console
        and not cards
        and role in (ItemViewRole.LIST, ItemViewRole.TABLE)
        and slots >= 12
    )
    print_icon_rows = (
        is_print
        and not cards
        and role in (ItemViewRole.LIST, ItemViewRole.TABLE)
        and slots >= 16
    )
    narrow_tree = role is ItemViewRole.TREE and slots < 16
    # Keep the grid for code, mixed style runs and bidi layout. Ordinary
    # names and headings have the full row as their hit area.
    ui_font = control_font or font
    ui_strong = meta_font = ui_font
    if typography is not None:
        ui_font = typography.meta if narrow_tree else typography.body
        ui_strong = typography.meta if narrow_tree else typography.body_strong
        meta_font = typography.meta
    selected_theme = text_theme
    if is_print:
        selected_theme = {
            key: replace(value, color=appearance.surface,
                         underline=appearance.surface if value.underline else None)
            for key, value in text_theme.items()
        }
    elif reference:
        selected_theme = _SELECTED_ITEM_THEME
    focused = bool(draw.state & ControlState.SELECTED)
    cell_w = max(1, anchor.width // max(1, slots))
    tab_advance = max(1, cell_w * 4)

    def paint_px_text(
        text: str,
        px_left: int,
        px_right: int,
        top: int,
        bottom: int,
        *,
        color,
        end: bool = False,
        bold: bool = False,
        use_font=None,
    ) -> None:
        if not text or px_right <= px_left:
            return
        if use_font is not None:
            active_font = use_font
            need_synth_bold = bold and callable(getattr(active_font, "set_bold", None))
        elif bold and ui_strong is not ui_font:
            active_font = ui_strong
            need_synth_bold = False
        else:
            active_font = ui_font
            need_synth_bold = bold and callable(getattr(active_font, "set_bold", None))
        box = _WideRect(px_left, top, px_right - px_left, max(1, bottom - top))
        clip = _bounded_pygame_rect(pygame_module, box, visible_anchor)
        if clip.width <= 0 or clip.height <= 0:
            return
        prior_bold = active_font.get_bold() if need_synth_bold else False
        if need_synth_bold:
            active_font.set_bold(True)
        try:
            if end:
                tw = _bounded_text_width(active_font, text, box.width, tab_advance)
                tx = max(px_left, px_right - tw)
            else:
                tx = px_left
            _paint_bounded_text(
                pygame_module,
                surface,
                active_font,
                text,
                color,
                clip,
                left=tx,
                right=px_right,
                top=top,
                bottom=bottom,
                tab_advance=tab_advance,
            )
        finally:
            if need_synth_bold:
                active_font.set_bold(prior_bold)

    def slot_edge(slot: int) -> int:
        return _partition_edge(anchor.left, anchor.width, min(max(slot, 0), slots), slots)

    def row_edge(row: int) -> int:
        return _partition_edge(anchor.top, anchor.height, min(max(row, 0), rows), rows)

    def width_of(text: str) -> int:
        return text_rules.cached_row(text, direction, True).width

    # A table's columns take their natural widths; the first gives way when
    # they do not fit.  In Console and Print, measure secondary columns in
    # pixels from the right edge (clear of any inline scrollbar) and give the
    # primary column all remaining width so headers and values never clip.
    column_starts: list[int] = []
    column_widths: list[int] = []
    table_px_bounds: list[tuple[int, int]] = []
    if role is ItemViewRole.TABLE:
        widths = []
        for index, column in enumerate(content.columns):
            natural = width_of(column.label) if header else 0
            for item in shown:
                if index < len(item.fields):
                    natural = max(natural, width_of(item.fields[index].text))
            widths.append(max(1, natural))
        gaps = _ITEM_GAP * (len(widths) - 1)
        if sum(widths) + gaps > slots:
            widths[0] = max(1, slots - gaps - sum(widths[1:]))
        start = 0
        for width in widths:
            column_starts.append(start)
            column_widths.append(width)
            start += width + _ITEM_GAP
        if widths:
            will_scroll = (
                not _has_adjacent_scrollbar(region, draw.bounds, ChromeOrientation.VERTICAL)
                and content.item_total > content.viewport_count > 0
            )
            right_edge_px = anchor.right - (20 if will_scroll else 14)
            col_gap_px = 16
            sec_px_widths: list[int] = []
            for index in range(1, len(content.columns)):
                col = content.columns[index]
                hdr_txt = col.label.upper() if (console and col.label.isascii()) else col.label
                pw = _bounded_text_width(meta_font, hdr_txt, anchor.width, tab_advance) if header else 0
                for item in shown:
                    if index < len(item.fields):
                        ftxt = item.fields[index].text
                        if console and col.kind is not ItemColumnKind.NUMBER and ftxt.isascii():
                            ftxt = ftxt.upper()
                        pw = max(pw, _bounded_text_width(meta_font, ftxt, anchor.width, tab_advance))
                sec_px_widths.append(max(cell_w, pw + 4))
            bounds_rev: list[tuple[int, int]] = []
            cursor_r = right_edge_px
            for pw in reversed(sec_px_widths):
                col_l = max(anchor.left + 14, cursor_r - pw)
                bounds_rev.append((col_l, cursor_r))
                cursor_r = max(anchor.left + 14, col_l - col_gap_px)
            col0_r = cursor_r if sec_px_widths else right_edge_px
            table_px_bounds = [(anchor.left + 14, max(anchor.left + 15, col0_r))] + list(reversed(bounds_rev))

    def paint_text(item_field, text, first, last, top, bottom, *, color, end=False, look=None,
                   px_left: int | None = None, px_right: int | None = None,
                   use_font=None):
        """Paint one field or label between slots FIRST and LAST as one
        paragraph, at LAST's side when END or right-to-left; a character
        the bounds cut is not drawn."""

        layout = text_rules.cached_row(text, direction, True)
        use_proportional = (
            (item_field is None or not item_field.runs)
            and not layout.rtl
            and (look is None or look.underline is None)
        )
        if use_proportional:
            pl = slot_edge(first) if px_left is None else px_left
            pr = slot_edge(last) if px_right is None else px_right
            chosen_font = (
                use_font
                if use_font is not None
                else (font if (end and item_field is not None) else ui_font)
            )
            paint_px_text(
                text,
                pl,
                pr,
                top,
                bottom,
                color=(
                    look.color
                    if (look is not None and look.color is not None and enabled)
                    else color
                ),
                end=end,
                bold=look is not None and look.bold,
                use_font=chosen_font,
            )
            return
        paint_layout(item_field, layout,
                     first, last, top, bottom, color=color, end=end, look=look)

    def paint_layout(item_field, layout, first, last, top, bottom, *, color, end=False,
                     look=None):
        """Paint one laid-out row or line between slots FIRST and LAST."""

        if last <= first:
            return
        start = last - layout.width if (end or layout.rtl) else first
        start = max(start, first)
        for placed in layout.characters:
            left_slot = start + placed.column
            right_slot = left_slot + placed.width
            if right_slot > last:
                continue
            left, right = slot_edge(left_slot), slot_edge(right_slot)
            clip = _clipped_python_rect(pygame_module, left, top, right, bottom, visible_anchor)
            if clip is None:
                continue
            char_look = look
            if item_field is not None and item_field.runs:
                meaning = item_field.meaning_at(placed.start)
                if meaning is not None:
                    char_look = row_theme.get(meaning)
            char_color = color
            if char_look is not None and char_look.color is not None and enabled:
                char_color = char_look.color
            _paint_cluster(
                pygame_module, surface, font, placed.text, char_color, clip,
                left=left, top=top, bottom=bottom,
                bold=char_look is not None and char_look.bold,
                italic=char_look is not None and char_look.italic,
            )
            if char_look is not None and char_look.underline is not None:
                underline = _clipped_python_rect(
                    pygame_module, left, bottom - 2, right, bottom - 1, clip
                )
                if underline is not None:
                    surface.fill(
                        char_look.underline if enabled else (appearance.disabled_text if (console or is_print) else _DISABLED_TEXT),
                        underline,
                    )

    parts: list[ItemPart] = []
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        navigation = role in (ItemViewRole.TREE, ItemViewRole.SECTIONS)
        background = appearance.surface
        if navigation and not (console or is_print):
            background = (17, 29, 34) if appearance.flowing else (21, 29, 40)
        surface.fill(background, visible_anchor)
        row = 0
        if header:
            top, bottom = row_edge(0), row_edge(1)
            hdr_pad_l = 14 if is_print else (14 if console else 0)
            hdr_pad_r = 14 if (is_print or console) else 0
            if role is ItemViewRole.TABLE:
                has_items = bool(shown)
                for index, column in enumerate(content.columns):
                    first = column_starts[index]
                    if table_px_bounds:
                        col_l, col_r = table_px_bounds[index]
                    else:
                        col_l = slot_edge(first)
                        col_r = slot_edge(column_starts[index] + column_widths[index])
                    if index == 0:
                        if has_items and console and console_dot_rows:
                            col_l = max(col_l, anchor.left + 32)
                        elif has_items and print_icon_rows:
                            col_l = max(col_l, anchor.left + 36)
                        elif console or is_print:
                            col_l = max(col_l, anchor.left + hdr_pad_l)
                    hdr_label = (
                        column.label.upper()
                        if console and column.label.isascii()
                        else column.label
                    )
                    paint_text(
                        None, hdr_label, first, column_starts[index] + column_widths[index], top, bottom,
                        color=appearance.muted_text if (console or is_print) else _MUTED_TEXT,
                        end=column.kind is ItemColumnKind.NUMBER,
                        px_left=col_l, px_right=col_r, use_font=meta_font,
                    )
            else:
                right = slots
                for index in range(len(content.columns) - 1, 0, -1):
                    label = content.columns[index].label
                    if not label:
                        continue
                    hdr_label = label.upper() if console and label.isascii() else label
                    width = width_of(hdr_label)
                    paint_text(
                        None, hdr_label, max(0, right - width), right, top, bottom,
                        color=(
                            (appearance.muted_text if enabled else appearance.disabled_text)
                            if (console or is_print)
                            else (_MUTED_TEXT if enabled else _DISABLED_TEXT)
                        ),
                        end=True,
                        px_right=anchor.right - hdr_pad_r if (console or is_print) else None,
                        use_font=meta_font if (console or is_print) else None,
                    )
                    right = max(0, right - width - _ITEM_GAP)
                if content.columns[0].label:
                    primary_hdr = content.columns[0].label
                    if console:
                        paint_text(
                            None, primary_hdr, 0, right, top, bottom,
                            color=accent_triad.bright if enabled else appearance.disabled_text,
                            look=TextLook(accent_triad.bright, bold=True),
                            px_left=anchor.left + hdr_pad_l,
                            use_font=meta_font,
                        )
                    elif is_print:
                        paint_text(
                            None, primary_hdr, 0, right, top, bottom,
                            color=appearance.text if enabled else appearance.disabled_text,
                            look=TextLook(appearance.text, bold=True),
                            px_left=anchor.left + hdr_pad_l,
                            use_font=meta_font,
                        )
                    else:
                        paint_text(
                            None, primary_hdr, 0, right, top, bottom,
                            color=_TEXT if enabled else _DISABLED_TEXT,
                            look=REFERENCE_TEXT_THEME[TextStyle.HEADING],
                        )
            line = _clipped_python_rect(
                pygame_module, anchor.left, bottom - 1, anchor.right, bottom, visible_anchor
            )
            if line is not None:
                surface.fill(
                    appearance.rule if (is_print or console) else _COLLECTION_BORDER,
                    line,
                )
            row = 1
        heading = TextLook(
            accent_triad.bright if console else appearance.text if is_print
            else appearance.accent if appearance.flowing else appearance.info,
            bold=True,
        )
        if cards:
            row = -content.viewport_row
        if not shown and content.empty_text:
            empty_row = row + (1 if rows > row + 1 else 0)
            empty_left = 1 if slots > 2 else 0
            empty_right = slots - 1 if slots > 2 else slots
            empty_width = max(1, empty_right - empty_left)
            empty_color = (
                (appearance.muted_text if enabled else appearance.disabled_text)
                if (console or is_print)
                else (_MUTED_TEXT if enabled else _DISABLED_TEXT)
            )
            if console or is_print:
                for empty_line in text_rules.cached_lines(
                    content.empty_text, direction, empty_width
                ):
                    if empty_row >= rows:
                        break
                    line_txt = "".join(p.text for p in empty_line.characters)
                    paint_px_text(
                        line_txt,
                        anchor.left + 14,
                        max(anchor.left + 15, anchor.right - 14),
                        row_edge(empty_row),
                        row_edge(empty_row + 1),
                        color=empty_color,
                        use_font=ui_font,
                    )
                    empty_row += 1
            else:
                for empty_line in text_rules.cached_lines(
                    content.empty_text, direction, empty_width
                ):
                    if empty_row >= rows:
                        break
                    paint_layout(
                        None,
                        empty_line,
                        empty_left,
                        empty_right,
                        row_edge(empty_row),
                        row_edge(empty_row + 1),
                        color=empty_color,
                    )
                    empty_row += 1
        prev_selected = False
        for item_index, item in enumerate(shown):
            item_rows = card_row_count(content, item, slots) if cards else unit_rows
            item_row = row
            top, bottom = row_edge(row), row_edge(row + item_rows)
            row += item_rows
            area = _clipped_python_rect(
                pygame_module, anchor.left, top, anchor.right, bottom, visible_anchor
            )
            if area is None:
                prev_selected = bool(item.state & ItemState.SELECTED)
                continue
            state = item.state
            unavailable = bool(state & ItemState.UNAVAILABLE)
            is_selected = bool(state & ItemState.SELECTED)
            row_theme = selected_theme if is_selected else text_theme
            if console:
                color = (
                    appearance.disabled_text if (not enabled or unavailable)
                    else appearance.text
                )
            elif is_print:
                color = (
                    appearance.disabled_text if (not enabled or unavailable)
                    else appearance.surface if is_selected
                    else appearance.text
                )
            else:
                color = _DISABLED_TEXT if (not enabled or unavailable) else _TEXT
            # Cards reserve a cell at either edge. Keep all style runs
            # and overlays inside their original row and field slots.
            radius = _flow_text_radius(min(slot_edge(1) - anchor.left,
                                          anchor.right - slot_edge(slots - 1))) if cards else 0
            console_pill_r = 0
            if console and not cards:
                pad_y = 3 if (bottom - top) >= 28 else (2 if (bottom - top) >= 18 else 1)
                pill_h = max(1, (bottom - top) - 2 * pad_y)
                console_pill_r = min(18 if slots >= 16 else 12, pill_h // 2)
            if cards:
                # One surface per transcript. Only the current result gets
                # a highlight. A second outline would crowd the two text rows.
                if is_selected:
                    fill = (
                        appearance.selection if is_print or appearance.flowing
                        else blend_rgb(accent_triad.accent, appearance.surface, 0.13) if console
                        else _TEXT_SELECTION if focused else (30, 44, 63)
                    )
                    paint_channel(
                        pygame_module, surface,
                        _WideRect(anchor.left, top, anchor.width, bottom - top), fill,
                        radius=0 if is_print else radius if appearance.flowing else 6,
                    )
                    if not is_print:
                        marker = _clipped_python_rect(
                            pygame_module, anchor.left + 2, top + 4,
                            min(slot_edge(1), anchor.left + 5), bottom - 4, visible_anchor,
                        )
                        if marker is not None:
                            ink = accent_triad.accent if console else appearance.accent
                            surface.fill(ink if focused else appearance.muted_text, marker)
                elif item_index > 0 and not prev_selected:
                    rule = _clipped_python_rect(
                        pygame_module, slot_edge(1), top, slot_edge(slots - 1), top + 1, visible_anchor,
                    )
                    if rule is not None:
                        surface.fill(appearance.rule if is_print else appearance.channel, rule)
            elif is_selected:
                if console:
                    pad_y = 3 if (bottom - top) >= 28 else (2 if (bottom - top) >= 18 else 1)
                    pill = _WideRect(
                        anchor.left + 1,
                        top + pad_y,
                        max(1, anchor.width - 2),
                        max(1, (bottom - top) - 2 * pad_y),
                    )
                    paint_channel(
                        pygame_module,
                        surface,
                        pill,
                        blend_rgb(accent_triad.accent, appearance.surface, 0.14),
                        radius=console_pill_r,
                        border=accent_triad.accent if focused else accent_triad.mid,
                        border_width=1.5 if focused else 1,
                    )
                elif is_print:
                    surface.fill(appearance.selection, area)
                elif appearance.flowing:
                    inset = 2 if bottom - top >= 26 and navigation else 0
                    paint_channel(
                        pygame_module, surface,
                        _WideRect(anchor.left, top + inset, anchor.width, bottom - top - 2 * inset),
                        appearance.selection, radius=8 if inset else 0,
                        border=appearance.accent if focused else appearance.border,
                    )
                else:
                    surface.fill(_TEXT_SELECTION if focused else (32, 49, 72), area)
            elif is_print and not cards and item_index > 0 and not prev_selected:
                sep = _clipped_python_rect(
                    pygame_module, anchor.left, top, anchor.right, top + 1, visible_anchor
                )
                if sep is not None:
                    surface.fill(appearance.rule, sep)
            prev_selected = is_selected
            if (reference and is_selected and enabled and not unavailable
                    and sections and item.depth):
                # A selected row stays visible while focus is in another
                # widget. The bright marker identifies the keyboard owner.
                marker = _clipped_python_rect(
                    pygame_module, anchor.left + 4, top + 4,
                    min(slot_edge(1), anchor.left + 7), bottom - 4, visible_anchor,
                )
                if marker is not None:
                    surface.fill(appearance.accent if draw.state & ControlState.SELECTED
                                 else appearance.info, marker)
            if state & ItemState.CURRENT:
                bar = _clipped_python_rect(
                    pygame_module, anchor.left, top + (2 if console else 0),
                    anchor.left + (3 if (console or is_print) else 2), bottom - (2 if console else 0),
                    visible_anchor,
                )
                if bar is not None:
                    surface.fill(
                        accent_triad.accent if console
                        else (appearance.surface if is_selected else appearance.border) if is_print
                        else (appearance.accent if appearance.flowing else _ACCENT[:3]),
                        bar,
                    )

            slot = 1 if cards else (1 if (is_print and role is ItemViewRole.LIST and slots >= 12) else 0)
            if role in (ItemViewRole.TREE, ItemViewRole.SECTIONS):
                slot = _ITEM_INDENT * item.depth
            line_top = top
            line_bottom = row_edge(item_row + 1) if cards else bottom
            row_px_left = slot_edge(slot)
            row_px_right = anchor.right
            if not cards and not (console or is_print):
                row_px_left += 5 if narrow_tree else 9
                row_px_right -= 3 if narrow_tree else 8
            elif console and not cards:
                pad_l = 4 if narrow_tree else max(14, console_pill_r)
                pad_r = 3 if narrow_tree else max(14, console_pill_r)
                row_px_left = anchor.left + pad_l + (item.depth * max(12, cell_w * 2) if role in (ItemViewRole.TREE, ItemViewRole.SECTIONS) else 0)
                row_px_right = max(row_px_left, anchor.right - pad_r)
            elif is_print and not cards:
                pad_l = 14 if slots >= 16 else 5 if slots >= 10 else 4
                pad_r = 14 if slots >= 16 else 3
                row_px_left = anchor.left + pad_l + (item.depth * max(12, cell_w * 2) if role in (ItemViewRole.TREE, ItemViewRole.SECTIONS) else 0)
                row_px_right = max(row_px_left, anchor.right - pad_r)
            disclosure = None
            if role is ItemViewRole.TREE:
                if state & ItemState.EXPANDABLE:
                    chev_color = (
                        (accent_triad.accent if is_selected else appearance.muted_text)
                        if console
                        else (appearance.surface if is_print and is_selected else appearance.secondary_text)
                    )
                    chev_size = max(6, min(8 if slots < 16 else 10, (line_bottom - line_top) // 3))
                    chev_cx = row_px_left + chev_size // 2 + 1
                    paint_chevron(
                        pygame_module,
                        surface,
                        chev_cx,
                        (line_top + line_bottom) // 2,
                        chev_size,
                        bool(state & ItemState.EXPANDED),
                        chev_color,
                        area,
                    )
                    disclosure = _clipped_python_rect(
                        pygame_module,
                        min(slot_edge(slot), row_px_left - 2),
                        line_top,
                        row_px_left + chev_size + 5,
                        line_bottom,
                        visible_anchor,
                    )
                    row_px_left += chev_size + (4 if slots < 16 else 7)
                    if is_print and slots >= 13:
                        icon_sz = max(10, min(11 if slots < 16 else 15, (line_bottom - line_top) - 6))
                        paint_folder_icon(
                            pygame_module,
                            surface,
                            row_px_left,
                            (line_top + line_bottom) // 2,
                            icon_sz,
                            appearance.surface if is_selected else appearance.text,
                            area,
                        )
                        row_px_left += icon_sz + (4 if slots < 16 else 7)
                else:
                    row_px_left += max(12, cell_w + 4)
                slot += _ITEM_MARK
            check_box = None
            if state & ItemState.CHECKABLE:
                box_left, box_right = slot_edge(slot), slot_edge(slot + 2)
                size = max(3, min(box_right - box_left, line_bottom - line_top) - 4)
                box_top = line_top + (line_bottom - line_top - size) // 2
                box_left += (box_right - box_left - size) // 2
                if console:
                    paint_channel(
                        pygame_module, surface,
                        _WideRect(box_left, box_top, size, size), appearance.surface,
                        radius=min(4, size // 3),
                        border=accent_triad.accent if (state & ItemState.CHECKED) else appearance.border,
                    )
                elif is_print:
                    _paint_clipped_border(
                        pygame_module, surface,
                        appearance.surface if is_selected else appearance.border,
                        left=box_left, top=box_top, right=box_left + size, bottom=box_top + size,
                        width=1, clip=visible_anchor,
                    )
                elif appearance.flowing:
                    paint_channel(pygame_module, surface,
                                  _WideRect(box_left, box_top, size, size), appearance.surface,
                                  radius=4, border=color)
                else:
                    _paint_clipped_border(
                        pygame_module, surface, color,
                        left=box_left, top=box_top, right=box_left + size, bottom=box_top + size,
                        width=1, clip=visible_anchor,
                    )
                if state & ItemState.CHECKED:
                    inner = _clipped_python_rect(
                        pygame_module, box_left + 2, box_top + 2,
                        box_left + size - 2, box_top + size - 2, visible_anchor,
                    )
                    if inner is not None:
                        surface.fill(
                            (
                                accent_triad.accent if console
                                else (appearance.surface if is_selected else appearance.border) if is_print
                                else (appearance.accent if appearance.flowing else _ACCENT[:3])
                            )
                            if enabled else (appearance.disabled_text if (console or is_print) else _DISABLED_TEXT),
                            inner,
                        )
                if not unavailable:
                    check_box = _clipped_python_rect(
                        pygame_module, slot_edge(slot), line_top,
                        slot_edge(slot + 2), line_bottom, visible_anchor,
                    )
                slot += _ITEM_CHECK
                row_px_left = max(row_px_left, slot_edge(slot))
            elif console_dot_rows and item.role is ItemRole.ITEM:
                dot_d = 7 if (line_bottom - line_top) >= 16 else 5
                dot_cx = anchor.left + max(16, console_pill_r + 2)
                dot_cy = (line_top + line_bottom) // 2
                primary_name = item.fields[0].text if item.fields else ""
                sec_names = tuple(f.text for f in item.fields[1:])
                dot_color = console_item_dot_color(
                    primary_name,
                    sec_names,
                    expandable=bool(state & ItemState.EXPANDABLE),
                    selected=is_selected,
                    current=bool(state & ItemState.CURRENT),
                    enabled=enabled,
                    unavailable=unavailable,
                    appearance=appearance,
                    pane_accent=accent_triad,
                )
                paint_dot(
                    pygame_module, surface, dot_cx, dot_cy, dot_d, dot_color, area,
                    glow=is_selected and enabled and not unavailable,
                )
                row_px_left = dot_cx + dot_d // 2 + 12
                slot += 2
            elif print_icon_rows and item.role is ItemRole.ITEM:
                icon_sz = max(13, min(15, (line_bottom - line_top) - 4))
                icon_color = (
                    appearance.disabled_text if (not enabled or unavailable)
                    else appearance.surface if is_selected
                    else appearance.text
                )
                is_folder = bool(state & ItemState.EXPANDABLE) or any(
                    f.text.strip().lower() in ("dir", "folder") for f in item.fields[1:]
                )
                if is_folder:
                    paint_folder_icon(
                        pygame_module, surface, row_px_left,
                        (line_top + line_bottom) // 2, icon_sz, icon_color, area,
                    )
                else:
                    paint_file_icon(
                        pygame_module, surface, row_px_left,
                        (line_top + line_bottom) // 2, icon_sz, icon_color, area,
                    )
                row_px_left += icon_sz + 8
                slot += 2
            fields = item.fields
            if narrow_tree and typography is not None:
                ui_font = typography.tab
                room = max(0, row_px_right - row_px_left)
                if _bounded_text_width(ui_font, fields[0].text, room, tab_advance) > room:
                    ui_font = min(
                        (typography.meta, typography.menu),
                        key=lambda face: _bounded_text_width(face, fields[0].text, room, tab_advance),
                    )
            row_primary_look = TextLook(bold=True) if (is_selected and enabled and not narrow_tree) else None
            if item.role is ItemRole.SECTION:
                rail_left = row_px_left + _bounded_text_width(
                    ui_strong, fields[0].text, anchor.width, tab_advance
                ) + 14
                if rail_left < anchor.right:
                    _alpha_line(
                        pygame_module, surface,
                        appearance.rule,
                        (rail_left, (line_top + line_bottom) // 2),
                        (anchor.right - 1, (line_top + line_bottom) // 2),
                    )
                paint_text(fields[0], fields[0].text, 0, slots, line_top, line_bottom,
                           color=color, look=heading, px_left=row_px_left, px_right=row_px_right)
            elif role is ItemViewRole.TABLE:
                for index, item_field in enumerate(fields):
                    first = max(column_starts[index], slot if index == 0 else 0)
                    last = column_starts[index] + column_widths[index]
                    if table_px_bounds:
                        col_l, col_r = table_px_bounds[index]
                        if index == 0:
                            col_l = max(row_px_left, col_l)
                    else:
                        col_l = slot_edge(first)
                        col_r = slot_edge(last)
                        if console or is_print:
                            if index == 0:
                                col_l = max(row_px_left, slot_edge(column_starts[0]))
                            if index == len(fields) - 1:
                                col_r = min(col_r, row_px_right)
                    col_color = color
                    if console and index > 0 and enabled and not unavailable:
                        col_color = accent_triad.bright if is_selected else appearance.muted_text
                    elif is_print and index > 0 and enabled and not unavailable:
                        col_color = appearance.surface if is_selected else appearance.muted_text
                    is_num_col = content.columns[index].kind is ItemColumnKind.NUMBER
                    cell_text = item_field.text
                    cell_font = meta_font if index else None
                    if index and console and not is_num_col and cell_text.isascii():
                        cell_text = cell_text.upper()
                    if index and not (console or is_print) and enabled and not unavailable:
                        col_color = appearance.secondary_text
                    paint_text(
                        item_field, cell_text, first,
                        last, line_top, line_bottom,
                        color=col_color,
                        end=is_num_col,
                        look=row_primary_look if index == 0 else None,
                        px_left=col_l, px_right=col_r, use_font=cell_font,
                    )
            elif cards:
                checkable = bool(state & ItemState.CHECKABLE)
                line_row = item_row
                for index, column in enumerate(content.columns):
                    if index:
                        first = 3
                    else:
                        first = 1 + (_CARD_CHECK if checkable else 0)
                    width = card_field_width(slots, index, checkable)
                    last = first + width
                    if index >= len(fields):
                        line_row += 1
                        continue
                    item_field = fields[index]
                    if column.wrap:
                        lines = text_rules.cached_lines(item_field.text, direction, width)
                    else:
                        lines = (text_rules.cached_row(item_field.text, direction, True),)
                    # Header labels and short prose use the UI face. Keep
                    # code, mixed styles, wrapped text and bidi on the grid.
                    runs = item_field.runs
                    plain_header = (
                        len(runs) == 1 and runs[0].meaning is TextStyle.HEADING
                        and runs[0].start == 0 and runs[0].end == len(item_field.text)
                    )
                    face = ui_strong if index == 0 else ui_font
                    body = appearance.secondary_text if index else appearance.text
                    ink = color if (is_print and is_selected) or unavailable or not enabled else body
                    room = slot_edge(last) - slot_edge(first)
                    ordinary = (
                        (not runs or plain_header) and len(lines) == 1
                        and not lines[0].rtl and "\t" not in item_field.text
                        and _bounded_text_width(face, item_field.text, room, tab_advance) <= room
                    )
                    if plain_header and enabled and not unavailable and not (is_print and is_selected):
                        ink = heading.color
                    for line in lines:
                        if 0 <= line_row < rows:
                            y0, y1 = row_edge(line_row), row_edge(line_row + 1)
                            if ordinary:
                                # Pair the caption with its value, leaving a
                                # little more space at the two outside edges.
                                gap = min(4, max(0, y1 - y0 - _font_height(face, cell_w)))
                                if index == 0:
                                    y0 += gap
                                elif index == len(fields) - 1:
                                    y1 -= gap
                                paint_px_text(
                                    item_field.text, slot_edge(first), slot_edge(last),
                                    y0, y1, color=ink, use_font=face,
                                )
                            else:
                                paint_layout(item_field, line, first, last, y0, y1, color=ink)
                        line_row += 1
            else:
                # Later fields sit at the row's end, the last one last.
                right = (
                    (slots - 1)
                    if ((console and console_dot_rows) or is_print) and slots >= 12
                    else slots
                )
                if console and enabled and not unavailable:
                    sec_color = accent_triad.bright if is_selected else appearance.muted_text
                elif is_print and enabled and not unavailable:
                    sec_color = appearance.surface if is_selected else appearance.muted_text
                else:
                    sec_color = _MUTED_TEXT if not unavailable else color
                for index in range(len(fields) - 1, 0, -1):
                    item_field = fields[index]
                    width = width_of(item_field.text)
                    paint_text(item_field, item_field.text, max(slot, right - width), right,
                               line_top, line_bottom, color=sec_color,
                               end=True)
                    right = max(slot, right - width - _ITEM_GAP)
                paint_text(fields[0], fields[0].text, slot, right, line_top, line_bottom,
                           color=color, look=row_primary_look,
                           px_left=row_px_left, px_right=min(slot_edge(right), row_px_right))
            parts.append(
                ItemPart(
                    item.item_key,
                    _pixel_rect(area),
                    item.role is ItemRole.ITEM and not unavailable,
                    None if disclosure is None else _pixel_rect(disclosure),
                    bool(state & ItemState.EXPANDED),
                    None if check_box is None else _pixel_rect(check_box),
                )
            )
        surface.set_clip(visible_anchor)
        if (reference or appearance.flowing) and focused and not cards:
            _paint_clipped_border(
                pygame_module, surface, appearance.accent if appearance.flowing else appearance.info,
                left=anchor.left, top=anchor.top, right=anchor.right, bottom=anchor.bottom,
                width=1, clip=visible_anchor,
            )
        if not _has_adjacent_scrollbar(region, draw.bounds, ChromeOrientation.VERTICAL):
            sb_total, sb_offset, sb_visible = 0, 0, 0
            if content.item_total > content.viewport_count > 0:
                sb_total = content.item_total
                sb_visible = content.viewport_count
                sb_offset = min(content.viewport_first, sb_total - sb_visible)
            elif cards and shown:
                total_card_rows = sum(card_row_count(content, item, slots) for item in shown)
                if total_card_rows > rows:
                    sb_total = total_card_rows
                    sb_visible = rows
                    sb_offset = min(content.viewport_row, sb_total - sb_visible)
            if sb_total > sb_visible > 0:
                _paint_inline_scrollbar(
                    pygame_module, surface, anchor, visible_anchor,
                    orientation=ChromeOrientation.VERTICAL,
                    total=sb_total, offset=sb_offset, visible=sb_visible,
                    focused=bool(draw.state & ControlState.SELECTED),
                    cell_w=max(1, region_rect.width // region.logical_cols),
                    cell_h=max(1, region_rect.height // region.logical_rows),
                    appearance=appearance,
                    pane_accent=pane_accent,
                )
    finally:
        surface.set_clip(prior_clip)
    rect = _pixel_rect(visible_anchor)
    if not enabled:
        return [ControlSurface(region.owner_id, region.owner_generation, draw.control_id, rect)]
    return [
        ItemHitTarget(
            _identity(region, draw.control_id), rect, content.content_revision, tuple(parts)
        )
    ]


_DOCUMENT_BULLETS = ("\u2022", "\u25e6", "\u25aa")
_DOCUMENT_QUOTE_BAR = "\u2502"
_DOCUMENT_CODE = (26, 32, 42)
_DOCUMENT_RULE = (94, 107, 126)


def _paint_document(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: DocumentDraw,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> list[HitMapEntry]:
    """Paint one document's blocks on the exact rows SEMANTIC-CONTENT-1
    gives, in the monospace font on the root's cell slots.

    The look is this renderer's: a quote is a bar in its first cell, a
    bullet item a bullet in its first cell (another at each deeper list), a
    numbered item its number and a full stop right-aligned before its last
    cell, clipped to its cells.  Headings take the theme's HEADING look,
    levels 1 and 2 underlined; code has a background across its text area;
    a rule is a line across it; a page's label is muted, with a line across
    the cells its lines leave, one cell clear of the label; and a figure's
    picture rows are not painted at all, so the CELL plane, or the figure's
    IMAGE above, shows there.
    """

    anchor, visible_anchor = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    content = draw.content
    slots = draw.bounds.cell_cols
    rows = draw.bounds.cell_rows
    enabled = bool(draw.state & ControlState.ENABLED)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    text_theme = (
        console_text_theme(appearance, accent_triad, TextLook)
        if console
        else print_text_theme(appearance, TextLook) if is_print
        else REFERENCE_TEXT_THEME
    )
    text_color = (
        (appearance.text if enabled else appearance.disabled_text)
        if (console or is_print)
        else (_TEXT if enabled else _DISABLED_TEXT)
    )
    muted_color = appearance.muted_text if (console or is_print) else _MUTED_TEXT
    disabled_color = appearance.disabled_text if (console or is_print) else _DISABLED_TEXT
    rule_color = appearance.rule if (console or is_print) else _DOCUMENT_RULE
    code_fill = appearance.channel if (console or is_print) else _DOCUMENT_CODE
    surface_fill = appearance.surface if (console or is_print) else _COLLECTION_SURFACE
    heading = text_theme[TextStyle.HEADING]
    placed = placed_blocks(content, slots)

    def slot_edge(slot: int) -> int:
        return _partition_edge(anchor.left, anchor.width, min(max(slot, 0), slots), slots)

    def row_edge(row: int) -> int:
        return _partition_edge(anchor.top, anchor.height, min(max(row, 0), rows), rows)

    def area(first: int, last: int, row: int):
        return _clipped_python_rect(
            pygame_module, slot_edge(first), row_edge(row), slot_edge(last),
            row_edge(row + 1), visible_anchor,
        )

    # The rows a figure's picture takes, with the slots of its text area.
    pictures: dict[int, tuple[int, int]] = {}
    for item in placed:
        if item.block.kind is BlockKind.FIGURE:
            indent = item.block.indent
            for row in range(item.content_top, item.text_top):
                if 0 <= row < rows:
                    pictures[row] = (indent, min(slots, indent + max(slots - indent, 1)))

    links: list[DocumentLink] = []

    def paint_line(block, line, row: int, first: int, last: int, base_look) -> None:
        """Paint one line of a block between slots FIRST and LAST, from its
        start edge; a character the text area's edge cuts is not drawn."""

        if not 0 <= row < rows:
            return
        top, bottom = row_edge(row), row_edge(row + 1)
        start = last - line.width if line.rtl else first
        for character in line.characters:
            left_slot = start + character.column
            right_slot = left_slot + character.width
            if left_slot < first or right_slot > last:
                continue
            left, right = slot_edge(left_slot), slot_edge(right_slot)
            clip = _clipped_python_rect(pygame_module, left, top, right, bottom, visible_anchor)
            if clip is None:
                continue
            look = base_look
            meaning = block.meaning_at(character.start)
            if meaning is not None:
                look = text_theme.get(meaning, look)
            color = text_color
            if look is not None and look.color is not None and enabled:
                color = look.color
            _paint_cluster(
                pygame_module, surface, font, character.text, color, clip,
                left=left, top=top, bottom=bottom,
                bold=look is not None and look.bold,
                italic=look is not None and look.italic,
            )
            if look is not None and look.underline is not None:
                underline = _clipped_python_rect(
                    pygame_module, left, bottom - 2, right, bottom - 1, clip
                )
                if underline is not None:
                    surface.fill(look.underline if enabled else disabled_color, underline)
            if meaning is TextStyle.LINK and character.text.strip():
                links.append(DocumentLink(_pixel_rect(clip), block.block_key, character.start))

    def paint_break(line, row: int, first: int, last: int) -> None:
        """A page's break: a line across the cells its label's line leaves
        between slots FIRST and LAST, one cell clear of the label."""

        if not 0 <= row < rows:
            return
        gap = 1 if line.width else 0
        if line.rtl:
            begin, end = first, last - line.width - gap
        else:
            begin, end = first + line.width + gap, last
        if end <= begin:
            return
        middle = (row_edge(row) + row_edge(row + 1)) // 2
        rect = _clipped_python_rect(
            pygame_module, slot_edge(begin), middle, slot_edge(end), middle + 1, visible_anchor
        )
        if rect is not None:
            surface.fill(rule_color, rect)

    def paint_mark(text: str, first: int, last: int, row: int, *, end: bool) -> None:
        """Paint a container's mark in its cells, at their end when END."""

        if not 0 <= row < rows or last <= first:
            return
        layout = text_rules.cached_row(text, text_rules.DIRECTION_LTR, True)
        start = (last - layout.width) if end else first
        top, bottom = row_edge(row), row_edge(row + 1)
        for character in layout.characters:
            left_slot = start + character.column
            if left_slot < first or left_slot + character.width > last:
                continue
            left, right = slot_edge(left_slot), slot_edge(left_slot + character.width)
            clip = _clipped_python_rect(pygame_module, left, top, right, bottom, visible_anchor)
            if clip is not None:
                _paint_cluster(pygame_module, surface, font, character.text, muted_color,
                               clip, left=left, top=top, bottom=bottom)

    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        for row in range(rows):
            picture = pictures.get(row)
            spans = ((0, slots),) if picture is None else ((0, picture[0]), (picture[1], slots))
            for first, last in spans:
                if last > first:
                    rect = area(first, last, row)
                    if rect is not None:
                        surface.fill(surface_fill, rect)
        for item in placed:
            block = item.block
            if item.top >= rows:
                break
            indent = block.indent
            width = max(slots - indent, 1)
            text_last = indent + width
            # Container marks: a quote's bar on every row of the block, and
            # on its rows before when they lie inside it; a list item's mark
            # on the first content row of the block that starts it.
            left = 0
            depth = 0
            for index, container in enumerate(block.containers):
                first, last = left, left + container.width
                left = last
                if container.kind is ContainerKind.QUOTE:
                    begin = item.top if index < block.rows_before_inside else item.content_top
                    for row in range(max(begin, 0), min(item.top + item.rows, rows)):
                        paint_mark(_DOCUMENT_QUOTE_BAR, first, last, row, end=False)
                    continue
                if not container.item_start:
                    if container.kind is ContainerKind.BULLET_ITEM:
                        depth += 1
                    continue
                if container.kind is ContainerKind.BULLET_ITEM:
                    mark = _DOCUMENT_BULLETS[depth % len(_DOCUMENT_BULLETS)]
                    depth += 1
                    paint_mark(mark, first, last, item.content_top, end=False)
                else:
                    paint_mark(f"{container.number}.", first, last - 1, item.content_top,
                               end=True)
            if block.kind is BlockKind.RULE:
                row = item.content_top
                if 0 <= row < rows:
                    middle = (row_edge(row) + row_edge(row + 1)) // 2
                    line = _clipped_python_rect(
                        pygame_module, slot_edge(indent), middle, slot_edge(text_last),
                        middle + 1, visible_anchor,
                    )
                    if line is not None:
                        surface.fill(rule_color, line)
                continue
            base_look = None
            if block.kind is BlockKind.HEADING:
                base_look = heading
                if block.level <= 2:
                    base_look = TextLook(heading.color, bold=True, underline=heading.color)
            elif block.kind is BlockKind.FIGURE:
                base_look = TextLook(muted_color, italic=True)
            elif block.kind is BlockKind.PAGE:
                base_look = TextLook(muted_color)
            if block.kind is BlockKind.CODE:
                for row in range(max(item.content_top, 0),
                                 min(item.content_top + len(item.lines), rows)):
                    rect = area(indent, text_last, row)
                    if rect is not None:
                        surface.fill(code_fill, rect)
            for index, line in enumerate(item.lines):
                paint_line(block, line, item.text_top + index, indent, text_last, base_look)
                if block.kind is BlockKind.PAGE:
                    paint_break(line, item.text_top + index, indent, text_last)
        if not appearance.flowing and not console and not is_print:
            _paint_clipped_border(
                pygame_module, surface,
                _ACCENT[:3] if draw.state & ControlState.SELECTED else _COLLECTION_BORDER,
                left=anchor.left, top=anchor.top, right=anchor.right, bottom=anchor.bottom,
                width=1, clip=visible_anchor,
            )
        if not _has_adjacent_scrollbar(region, draw.bounds, ChromeOrientation.VERTICAL):
            doc_total = sum(item.rows for item in placed)
            if doc_total > rows > 0:
                _paint_inline_scrollbar(
                    pygame_module, surface, anchor, visible_anchor,
                    orientation=ChromeOrientation.VERTICAL,
                    total=doc_total, offset=min(content.viewport_row, doc_total - rows),
                    visible=rows, focused=bool(draw.state & ControlState.SELECTED),
                    cell_w=max(1, region_rect.width // region.logical_cols),
                    cell_h=max(1, region_rect.height // region.logical_rows),
                    appearance=appearance,
                    pane_accent=pane_accent,
                )
    finally:
        surface.set_clip(prior_clip)
    rect = _pixel_rect(visible_anchor)
    if not enabled:
        return [ControlSurface(region.owner_id, region.owner_generation, draw.control_id, rect)]
    return [
        DocumentHitTarget(
            _identity(region, draw.control_id), rect, content.content_revision, tuple(links)
        )
    ]


def _paint_field_text(
    pygame_module, surface, font, identity, slot, slot_clip, content, *,
    enabled: bool, editing: bool, cell_width: int,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> TextHitTarget | None:
    """Paint a TEXT field's value in SLOT as one TEXT_AREA row at its
    scroll, with its selection and caret while EDITING; an empty value
    shows its placeholder (RETAINED-1 section 9.2).  Returns the value
    slot's text target when the field is writable."""

    columns = content.value_bounds.cols
    placeholder = not content.text
    shown = content.placeholder if placeholder else content.text
    layout = text_rules.cached_row(shown, text_rules.DIRECTION_AUTO, True)
    shift = _text_area_shift(layout, 0 if placeholder else content.scroll, columns)
    low, high = sorted((content.anchor, content.caret))
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)

    # Share the inset text grid with pointer placement. Keep the full
    # value slot clickable, including its left and right padding.
    text_pad = min(8, slot.width // 20) if slot.height >= 24 else 0
    text_left = slot.left + text_pad
    text_width = max(1, slot.width - 2 * text_pad)

    def slot_edge(index: int) -> int:
        return _partition_edge(text_left, text_width, index, columns)

    if placeholder:
        color = appearance.muted_text if enabled else appearance.disabled_text
    else:
        color = (
            (appearance.text if enabled else appearance.disabled_text)
            if (console or is_print) else (_TEXT if enabled else _DISABLED_TEXT)
        )
    for placed in layout.characters:
        first = placed.column + shift
        last = first + placed.width
        if last <= 0 or first >= columns:
            continue
        left = slot_edge(max(first, 0))
        right = slot_edge(min(last, columns))
        if editing and not placeholder and low <= placed.start < high:
            selected = _clipped_python_rect(
                pygame_module, left, slot.top, right, slot.bottom, slot_clip)
            if selected is not None:
                sel_fill = (
                    blend_rgb(accent_triad.accent, appearance.channel, 0.28)
                    if console
                    else print_selection_tint(appearance) if is_print
                    else (appearance.selection if appearance.flowing else _TEXT_SELECTION)
                )
                surface.fill(sel_fill, selected)
        # A character the slot's edge cuts is not drawn (APT-1-TEXT Section 6).
        if first < 0 or last > columns or placed.text == "\t":
            continue
        glyph_clip = _clipped_python_rect(
            pygame_module, left, slot.top, right, slot.bottom, slot_clip)
        if glyph_clip is not None:
            _paint_cluster(pygame_module, surface, font, placed.text, color, glyph_clip,
                           left=left, top=slot.top, bottom=slot.bottom)
    if editing:
        # APT-1-TEXT Section 9.2, as for a text area's caret.
        caret_layout = layout if not placeholder else text_rules.cached_row(
            "", text_rules.DIRECTION_AUTO, True)
        caret_shift = shift if not placeholder else _text_area_shift(caret_layout, 0, columns)
        placed = caret_layout.caret_character(0 if placeholder else content.caret)
        if placed is None:
            edge = (0 if caret_layout.rtl else caret_layout.width) + caret_shift
        elif placed.level & 1:
            edge = placed.column + placed.width + caret_shift
        else:
            edge = placed.column + caret_shift
        if 0 <= edge <= columns:
            caret_w = 1 if appearance.flowing else 2
            caret_x = min(slot_edge(edge), slot.right - caret_w)
            inset = max(1, (slot.height - _font_height(font, slot.height)) // 2) if slot.height > 2 else 0
            caret = _clipped_python_rect(
                pygame_module, caret_x, slot.top + inset, caret_x + caret_w,
                slot.bottom - inset, slot_clip)
            if caret is not None:
                surface.fill(
                    accent_triad.accent if console
                    else appearance.border if is_print
                    else appearance.accent,
                    caret,
                )
    if not content.is_placeable or not enabled:
        return None
    return TextHitTarget(
        identity, ControlKind.FIELD, _pixel_rect(slot_clip),
        text_left, slot.top, text_width, slot.height,
        content.content_revision, 0, content.scroll, 1, columns,
        rows=((0, 0, content.text),),
    )


def _paint_field(
    pygame_module, surface, font, region, region_rect, draw: FieldDraw,
    cell_width: int, cell_height: int, *, hovered, pressed,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    typography: LookTypography | None = None,
) -> list[HitMapEntry]:
    """Render committed field values in explicit, independently clipped slots."""
    anchor, visible = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds,
    )
    if visible.width <= 0 or visible.height <= 0:
        return []
    entries: list[HitMapEntry] = [ControlSurface(
        region.owner_id, region.owner_generation, draw.control_id, _pixel_rect(visible),
    )]
    content = draw.content
    identity = _identity(region, draw.control_id)
    enabled = bool(draw.state & ControlState.ENABLED)
    writable = enabled and not content.read_only
    selected = bool(draw.state & ControlState.SELECTED)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    label_font = (
        (typography.menu if console else typography.body_strong)
        if (typography is not None and (console or is_print))
        else font
    )
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible)
        surface.fill(
            appearance.surface if (console or is_print or appearance.flowing) else _COLLECTION_SURFACE,
            visible,
        )
        for bounds, text, is_value in (
            (content.label_bounds, draw.label, False),
            (content.value_bounds, content.display_text, True),
        ):
            if bounds.empty:
                continue
            slot = _WideRect(anchor.left + bounds.x * cell_width,
                             anchor.top + bounds.y * cell_height,
                             bounds.cols * cell_width, bounds.rows * cell_height)
            slot_clip = _bounded_pygame_rect(pygame_module, slot, visible)
            if slot_clip.width <= 0 or slot_clip.height <= 0:
                continue
            surface.set_clip(slot_clip)
            color = (
                (appearance.text if enabled else appearance.disabled_text)
                if (console or is_print) else (_TEXT if enabled else _DISABLED_TEXT)
            )
            if is_value:
                hot = writable and (selected or identity in (hovered, pressed))
                v_pad = 4 if slot.height >= 30 else (1 if slot.height >= 16 else 0)
                box = _WideRect(slot.left, slot.top + v_pad, slot.width, slot.height - 2 * v_pad)
                if console:
                    paint_channel(
                        pygame_module, surface, box, appearance.channel,
                        radius=min(box.height // 2, 10),
                        border=accent_triad.accent if hot else appearance.border,
                        border_width=1.5 if hot else 1.0,
                    )
                elif is_print:
                    box_clip = _bounded_pygame_rect(pygame_module, box, slot_clip)
                    if box_clip.width > 0 and box_clip.height > 0:
                        surface.fill((243, 243, 238) if writable else (238, 238, 233), box_clip)
                        _paint_clipped_border(
                            pygame_module,
                            surface,
                            appearance.accent if hot else appearance.border,
                            left=box.left,
                            top=box.top,
                            right=box.right,
                            bottom=box.bottom,
                            width=2 if hot else 1,
                            clip=box_clip,
                        )
                elif writable and content.kind is FieldKind.TEXT:
                    paint_channel(
                        pygame_module, surface, box, appearance.channel if appearance.flowing else _GRID_CELL,
                        radius=9 if appearance.flowing else 5,
                        border=(appearance.accent if appearance.flowing else appearance.info) if hot else appearance.rule,
                    )
                else:
                    background = ((appearance.selection if hot else appearance.channel)
                                  if appearance.flowing else (_TEXT_SELECTION if hot else _GRID_CELL))
                    surface.fill(background, slot_clip)
                    if hot:
                        _alpha_line(pygame_module, surface,
                                    appearance.accent if appearance.flowing else _ACCENT,
                                    (slot.left, slot.bottom - 1), (slot.right - 1, slot.bottom - 1))
                if content.read_only and enabled:
                    color = appearance.text if (console or is_print) else _MUTED_TEXT
                if content.kind is FieldKind.TEXT:
                    target = _paint_field_text(
                        pygame_module, surface, font, identity, slot, slot_clip, content,
                        enabled=enabled, editing=selected and writable,
                        cell_width=cell_width, appearance=appearance,
                        pane_accent=pane_accent,
                    )
                    if target is not None:
                        entries.append(target)
                    continue
                if writable:
                    entries.append(FieldHitTarget(
                        identity, ControlKind.FIELD, _pixel_rect(slot_clip),
                        content.content_revision, content.is_adjustable,
                    ))
            else:
                if console and content.read_only and enabled:
                    color = accent_triad.accent
                elif is_print and content.read_only and enabled:
                    color = appearance.text
                else:
                    color = (
                        (appearance.muted_text if enabled else appearance.disabled_text)
                        if (console or is_print) else (_MUTED_TEXT if enabled else _DISABLED_TEXT)
                    )
            left = slot.left + (6 if (console or is_print) and is_value and slot.width > 16 else 0)
            right = slot.right - (6 if (console or is_print) and is_value and slot.width > 16 else 0)
            tab_advance = max(1, cell_width * 4)
            if is_value and content.kind is FieldKind.INTEGER:
                width = _bounded_text_width(font, text, max(0, right - left), tab_advance)
                if width <= max(0, right - left):
                    left = right - width
            if console and not is_value:
                paint_tracked_text(
                    pygame_module, surface, label_font, text, color,
                    left=left, right=right, center_y=slot.centery,
                    clip=slot_clip, tracking=1, uppercase=True,
                    bold=content.read_only and enabled,
                )
            elif is_print and not is_value and content.read_only and enabled:
                use_bold = typography is None and callable(getattr(label_font, "set_bold", None))
                prior_bold = label_font.get_bold() if use_bold else False
                if use_bold:
                    label_font.set_bold(True)
                try:
                    _paint_bounded_text(
                        pygame_module, surface, label_font, text, color, slot_clip,
                        left=left, right=right, top=slot.top, bottom=slot.bottom,
                        tab_advance=tab_advance,
                    )
                finally:
                    if use_bold:
                        label_font.set_bold(prior_bold)
            else:
                _paint_bounded_text(
                    pygame_module, surface, font if is_value else label_font, text, color, slot_clip,
                    left=left, right=right, top=slot.top, bottom=slot.bottom,
                    tab_advance=tab_advance,
                )
    finally:
        surface.set_clip(prior_clip)
    return entries


_SEVERITY_COLORS = {
    StatusSeverity.NEUTRAL: _TEXT,
    StatusSeverity.INFO: (143, 199, 245),
    StatusSeverity.SUCCESS: (132, 246, 218),
    StatusSeverity.WARNING: (248, 202, 126),
    StatusSeverity.ERROR: (250, 145, 146),
}
_BUTTON_SURFACE = (36, 45, 58)
_DESTRUCTIVE = (250, 145, 146)


def _paint_dialog(
    pygame_module, surface, font, region, region_rect, draw: DialogDraw,
    cell_width: int, cell_height: int, *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> list[HitMapEntry]:
    """Paint a dialog's frame and background over its root, its title, and
    its message lines in their slots, one line a row and never rewrapped
    (RETAINED-1 section 9.3).  Its contents paint over it.  A press on the
    root starts no raw gesture and goes nowhere; a wheel over a dialog that
    is not a notice scrolls its message."""

    anchor, visible = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds,
    )
    if visible.width <= 0 or visible.height <= 0:
        return []
    content = draw.content
    severity = StatusSeverity(content.severity)
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    accent = (
        console_severity_color(severity, appearance, accent_triad)
        if console
        else print_severity_color(severity, appearance) if is_print
        else _SEVERITY_COLORS[severity]
    )
    neutral = severity is StatusSeverity.NEUTRAL
    tab_advance = max(1, cell_width * 4)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible)
        if console:
            border = accent_triad.accent if neutral else accent
            paint_channel(
                pygame_module,
                surface,
                anchor,
                appearance.popup_surface,
                radius=min(18, max(8, cell_height // 2)),
                border=border,
                border_width=1.5,
            )
        elif is_print:
            border = appearance.border if neutral else accent
            surface.fill(appearance.popup_surface, visible)
            _paint_clipped_border(
                pygame_module, surface, border, left=anchor.left, top=anchor.top,
                right=anchor.right, bottom=anchor.bottom, width=3, clip=visible,
            )
        else:
            if appearance.flowing:
                surface.fill(appearance.channel if content.notice else appearance.surface, visible)
            else:
                surface.fill(_GRID_CELL if content.notice else _COLLECTION_SURFACE, visible)
            border = ((appearance.border if appearance.flowing else _COLLECTION_BORDER)
                      if neutral else accent)
            _paint_clipped_border(
                pygame_module, surface, border, left=anchor.left, top=anchor.top,
                right=anchor.right, bottom=anchor.bottom, width=1, clip=visible,
            )
        if content.notice and not neutral and not console:
            # A notice marks its meaning on its leading edge as well.
            stripe = _clipped_python_rect(
                pygame_module, anchor.left, anchor.top, anchor.left + (4 if is_print else 2), anchor.bottom, visible)
            if stripe is not None:
                surface.fill(accent, stripe)
        slots = []
        title_color = (
            (accent_triad.bright if neutral else accent) if console
            else (appearance.text if neutral else accent) if is_print
            else _TEXT
        )
        body_color = (
            (appearance.text if neutral or content.notice else accent)
            if (console or is_print) else (_TEXT if neutral or content.notice else accent)
        )
        if not content.title_bounds.empty:
            slots.append((content.title_bounds, (draw.title,), None, title_color, True))
        if not content.message_bounds.empty:
            slots.append((
                content.message_bounds,
                content.lines,
                content.line_looks if content.has_line_looks else None,
                body_color,
                False,
            ))
        has_scrollbar = (
            content.has_scroll
            and content.scroll_total > content.scroll_view
            and not content.message_bounds.empty
        )
        if console:
            look_colors = {
                DialogLineLook.TEXT: body_color,
                DialogLineLook.LABEL: appearance.warning,
                DialogLineLook.VALUE: accent_triad.bright,
                DialogLineLook.FAULT: appearance.error,
                DialogLineLook.HEADING: accent_triad.bright,
                DialogLineLook.HINT: appearance.muted_text,
            }
        elif is_print:
            look_colors = {
                DialogLineLook.TEXT: body_color,
                DialogLineLook.LABEL: appearance.text,
                DialogLineLook.VALUE: appearance.accent,
                DialogLineLook.FAULT: appearance.error,
                DialogLineLook.HEADING: appearance.text,
                DialogLineLook.HINT: appearance.muted_text,
            }
        else:
            look_colors = {
                DialogLineLook.TEXT: _TEXT if neutral or content.notice else accent,
                DialogLineLook.LABEL: (235, 206, 130),
                DialogLineLook.VALUE: (148, 224, 240),
                DialogLineLook.FAULT: _SEVERITY_COLORS[StatusSeverity.ERROR],
                DialogLineLook.HEADING: _TEXT,
                DialogLineLook.HINT: _MUTED_TEXT,
            }
        for bounds, lines, looks, default_color, is_title in slots:
            slot = _WideRect(anchor.left + bounds.x * cell_width,
                             anchor.top + bounds.y * cell_height,
                             bounds.cols * cell_width, bounds.rows * cell_height)
            is_message = bounds == content.message_bounds and not content.message_bounds.empty
            text_right = slot.right - (6 if is_message and has_scrollbar and slot.width > 12 else 0)
            for index, line in enumerate(lines):
                top = slot.top + index * cell_height
                line_rect = _WideRect(slot.left, top, max(0, text_right - slot.left), cell_height)
                line_clip = _bounded_pygame_rect(pygame_module, line_rect, visible)
                if line_clip.width <= 0 or line_clip.height <= 0 or not line:
                    continue
                if console and is_title:
                    paint_tracked_text(
                        pygame_module, surface, font, line, default_color,
                        left=slot.left, right=text_right, center_y=top + cell_height // 2,
                        clip=line_clip, tracking=max(1, cell_width // 5), uppercase=True,
                    )
                    continue
                look = looks[index] if looks is not None and index < len(looks) else None
                color = look_colors.get(look, default_color) if look is not None else default_color
                bold = look in (DialogLineLook.LABEL, DialogLineLook.FAULT, DialogLineLook.HEADING)
                styled = bold and callable(getattr(font, "set_bold", None))
                if styled:
                    prior_bold = font.get_bold()
                    font.set_bold(True)
                try:
                    _paint_bounded_text(
                        pygame_module, surface, font, line, color, line_clip,
                        left=_label_left(font, line, slot.left, text_right, tab_advance),
                        right=text_right, top=top, bottom=top + cell_height,
                        tab_advance=tab_advance,
                    )
                finally:
                    if styled:
                        font.set_bold(prior_bold)
            if is_message and has_scrollbar:
                _paint_inline_scrollbar(
                    pygame_module, surface, slot, visible,
                    orientation=ChromeOrientation.VERTICAL,
                    total=content.scroll_total,
                    offset=content.scroll_top,
                    visible=content.scroll_view,
                    focused=True,
                    cell_w=cell_width,
                    cell_h=cell_height,
                    appearance=appearance,
                    pane_accent=pane_accent,
                )
    finally:
        surface.set_clip(prior_clip)
    if content.notice:
        return [ControlSurface(region.owner_id, region.owner_generation, draw.control_id,
                               _pixel_rect(visible))]
    return [DialogHitTarget(_identity(region, draw.control_id), _pixel_rect(visible))]


def _paint_button(
    pygame_module, surface, font, region, region_rect, draw: ButtonDraw,
    cell_width: int, cell_height: int, *, hovered, pressed,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> list[HitMapEntry]:
    """Paint a button in its root: a default button filled with the accent,
    a destructive one marked in red, the one with the keyboard ringed, a
    disabled one muted (RETAINED-1 section 9.4).  An enabled button is an
    ACTIVATE target; a disabled one is a surface that takes no input."""

    anchor, visible = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds,
    )
    if visible.width <= 0 or visible.height <= 0:
        return []
    content = draw.content
    identity = _identity(region, draw.control_id)
    enabled = bool(draw.state & ControlState.ENABLED)
    focused = bool(draw.state & ControlState.SELECTED)
    hot = enabled and identity in (hovered, pressed)
    is_pressed = enabled and identity == pressed
    console = appearance.is_console
    is_print = appearance.is_print
    accent_triad = pane_accent or appearance.pane_accent(0)
    accent = (
        accent_triad.accent if console
        else appearance.border if is_print
        else (appearance.accent if appearance.flowing else _ACCENT[:3])
    )
    if console:
        if not enabled:
            fill, text, edge = appearance.surface, appearance.disabled_text, appearance.border
        elif content.default:
            fill, text, edge = accent, appearance.surface, accent
        elif content.destructive:
            fill = blend_rgb(appearance.error, appearance.surface, 0.18) if hot else appearance.surface
            text, edge = appearance.error, appearance.error
        else:
            fill = blend_rgb(accent, appearance.surface, 0.16) if (hot or focused) else appearance.surface
            text = appearance.text
            edge = accent if (hot or focused) else appearance.border
    elif is_print:
        if not enabled:
            fill, text, edge = appearance.surface, appearance.disabled_text, appearance.rule
        elif content.default or is_pressed:
            fill, text, edge = appearance.border, appearance.surface, appearance.border
        elif content.destructive:
            fill = appearance.channel if hot else appearance.surface
            text, edge = appearance.error, appearance.error
        else:
            fill = appearance.channel if hot else appearance.surface
            text, edge = appearance.text, appearance.border
    else:
        if not enabled:
            fill, text, edge = _GRID_CELL, _DISABLED_TEXT, _COLLECTION_BORDER
        elif content.default:
            fill, text, edge = accent, (12, 16, 22), accent
        elif content.destructive:
            fill, text, edge = (_TEXT_SELECTION if hot else _BUTTON_SURFACE), _DESTRUCTIVE, _DESTRUCTIVE
        else:
            fill = _TEXT_SELECTION if hot else _BUTTON_SURFACE
            text, edge = _TEXT, (appearance.border if appearance.flowing else _COLLECTION_BORDER)
    if enabled and appearance.look == "reference":
        if content.default:
            fill = blend_rgb(appearance.accent, appearance.surface, 0.72) if is_pressed else (
                blend_rgb(appearance.text, appearance.accent, 0.3) if hot else appearance.accent
            )
            edge = fill
        elif is_pressed:
            fill = (26, 53, 86)
        elif not content.destructive:
            edge = appearance.info if hot else (74, 93, 118)
    tab_advance = max(1, cell_width * 4)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible)
        surface.fill(appearance.surface, visible)
        pad_y = 4 if anchor.height >= 30 else (1 if anchor.height >= 12 else 0)
        label_width = _bounded_text_width(font, draw.label, anchor.width, tab_advance)
        pad_x = min(4, max(0, (anchor.width - label_width) // 4))
        box = _WideRect(
            anchor.left + pad_x, anchor.top + pad_y,
            anchor.width - 2 * pad_x, anchor.height - 2 * pad_y,
        )
        if focused and enabled:
            edge = appearance.accent if is_print else appearance.text
        if is_print:
            surface.fill(fill, _bounded_pygame_rect(pygame_module, box, visible))
            _paint_clipped_border(
                pygame_module, surface, edge,
                left=box.left, top=box.top, right=box.right, bottom=box.bottom,
                width=2 if focused else 1, clip=visible,
            )
        else:
            radius = min(box.height // 2, 22) if console else 9 if appearance.flowing else 5
            paint_channel(
                pygame_module, surface, box, fill, radius=radius, border=edge,
                border_width=2 if focused and enabled else 1,
            )
        shortcut_width = 0
        if draw.shortcut:
            shortcut_width = min(anchor.width // 2, _bounded_text_width(
                font, draw.shortcut, anchor.width, tab_advance))
            shortcut_right = anchor.right - cell_width // 2
            shortcut_left = shortcut_right - shortcut_width
            sc_color = (
                (appearance.surface if ((content.default or (is_print and is_pressed)) and enabled)
                 else appearance.muted_text if enabled else appearance.disabled_text)
                if (console or is_print) else (
                    text if content.default and enabled else _MUTED_TEXT if enabled else _DISABLED_TEXT
                )
            )
            _paint_bounded_text(
                pygame_module, surface, font, draw.shortcut,
                sc_color,
                _bounded_pygame_rect(pygame_module, _WideRect(
                    shortcut_left, anchor.top, shortcut_width, anchor.height), visible),
                left=_label_left(font, draw.shortcut, shortcut_left, shortcut_right,
                                 tab_advance),
                right=shortcut_right, top=anchor.top, bottom=anchor.bottom,
                tab_advance=tab_advance,
            )
        room = anchor.width - shortcut_width - (cell_width if shortcut_width else 0)
        if console:
            tracking = max(1, cell_width // 6)
            lbl_w = tracked_text_width(font, draw.label, tracking)
            lbl_left = anchor.left + max(4, (room - lbl_w) // 2)
            paint_tracked_text(
                pygame_module, surface, font, draw.label, text,
                left=lbl_left, right=anchor.left + room - 2,
                center_y=anchor.centery, clip=visible,
                tracking=tracking, uppercase=True,
                bold=bool(content.default and enabled),
            )
        else:
            _paint_bounded_text(
                pygame_module, surface, font, draw.label, text, visible,
                left=_label_left(font, draw.label, anchor.left, anchor.left + room, tab_advance,
                                 center=True),
                right=anchor.left + room, top=anchor.top, bottom=anchor.bottom,
                tab_advance=tab_advance,
            )
    finally:
        surface.set_clip(prior_clip)
    rect = _pixel_rect(visible)
    if not enabled:
        return [ControlSurface(region.owner_id, region.owner_generation, draw.control_id, rect)]
    return [ControlHitTarget(identity, ControlKind.BUTTON, rect)]


def _paint_taskbar(
    pygame_module, surface, font, region, region_rect, draw: TaskBarDraw,
    cell_width: int, cell_height: int, *, hovered, pressed,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accents: PaneAccentMap | None = None,
    typography: LookTypography | None = None,
) -> list[HitMapEntry]:
    """Paint task entries in their authored slots; gaps never become targets."""
    anchor, visible_anchor = _semantic_root_rects(
        pygame_module, surface, region, region_rect, draw.bounds,
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    entries: list[HitMapEntry] = [ControlSurface(
        region.owner_id, region.owner_generation, draw.control_id,
        _pixel_rect(visible_anchor),
    )]
    root_enabled = bool(draw.state & ControlState.ENABLED)
    console = appearance.is_console
    is_print = appearance.is_print
    tb_font = typography.taskbar if typography is not None else font
    tb_strong = (
        typography.taskbar_strong
        if (typography is not None and (console or is_print))
        else tb_font
    )
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        surface.fill(
            appearance.surface if (console or is_print or appearance.flowing) else _COLLECTION_SURFACE,
            visible_anchor,
        )
        if is_print:
            top_rule_h = 2 if anchor.height >= 10 else 1
            top_rule = _clipped_python_rect(
                pygame_module, anchor.left, anchor.top, anchor.right, anchor.top + top_rule_h, visible_anchor
            )
            if top_rule is not None:
                surface.fill(appearance.border, top_rule)
        task_ordinal = 0
        for task in draw.tasks:
            rect = _bounds_rect(pygame_module, anchor, task.bounds, cell_width, cell_height)
            is_launcher = console_task_is_launcher(task.kind)
            if not is_launcher:
                t_accent = (
                    pane_accents.for_task(task_ordinal, appearance)
                    if pane_accents is not None else appearance.pane_accent(task_ordinal)
                )
                task_ordinal += 1
            else:
                t_accent = appearance.pane_accent(0)
            visible = _bounded_pygame_rect(pygame_module, rect, visible_anchor)
            if visible.width <= 0 or visible.height <= 0:
                continue
            surface.set_clip(visible)
            identity = _identity(region, task.control_id)
            enabled = root_enabled and bool(task.state & ControlState.ENABLED)
            selected = enabled and bool(task.state & ControlState.SELECTED)
            minimized = bool(task.state & ControlState.MINIMIZED)
            hot = enabled and identity in (hovered, pressed)
            is_pressed = enabled and identity == pressed
            display_label = clean_taskbar_label(task.label, task.kind, task.state)
            text = display_label + ("  " + task.shortcut if task.shortcut else "")
            advance = max(1, cell_width * 4)
            width = _bounded_text_width(tb_font, text, rect.width, advance)
            # Use only genuinely unused space for curves; long labels retain
            # the whole slot and square edges rather than losing edge text.
            spare = max(0, rect.width - width)
            padding = min(cell_width, spare // 2)
            inset_x = min(2, max(0, padding - 1))
            inset_y = min(2, max(0, (rect.height - _font_height(tb_font, cell_height)) // 2))
            material = _WideRect(rect.left + inset_x, rect.top + inset_y,
                                 rect.width - 2 * inset_x, rect.height - 2 * inset_y)
            if console:
                pad_y = 3 if rect.height >= 28 else (1 if rect.height >= 14 else 0)
                pill = _WideRect(
                    rect.left + 1,
                    rect.top + pad_y,
                    max(1, rect.width - 2),
                    max(1, rect.height - 2 * pad_y),
                )
                pill_r = min(pill.height // 2, 22)
                launcher_unstarted = is_launcher and task.label.strip().startswith("<")
                if selected:
                    paint_channel(
                        pygame_module, surface, pill, t_accent.accent, radius=pill_r,
                    )
                    foreground = appearance.surface
                elif is_launcher:
                    if hot:
                        paint_channel(
                            pygame_module, surface, pill,
                            blend_rgb(appearance.accent, appearance.surface, 0.12),
                            radius=pill_r, border=appearance.border, border_width=1.5,
                        )
                    foreground = (
                        appearance.disabled_text if not enabled
                        else (appearance.text if hot else appearance.muted_text)
                    )
                elif minimized:
                    if hot:
                        paint_channel(
                            pygame_module, surface, pill,
                            blend_rgb(t_accent.accent, appearance.surface, 0.14),
                            radius=pill_r, border=appearance.border, border_width=1.5,
                        )
                    foreground = appearance.muted_text if enabled else appearance.disabled_text
                else:
                    pill_fill = (
                        blend_rgb(t_accent.accent, appearance.surface, 0.14) if hot
                        else (0, 0, 0, 0)
                    )
                    pill_border = t_accent.accent if hot else appearance.border
                    paint_channel(
                        pygame_module, surface, pill, pill_fill,
                        radius=pill_r, border=pill_border, border_width=1.5,
                    )
                    foreground = (
                        appearance.disabled_text if not enabled
                        else appearance.text
                    )
                mark_space = 0
                if pill.width >= 36:
                    dot_x = pill.left + max(10, pill.height // 3)
                    dot_d = 7 if pill.height >= 24 else 5
                    if not is_launcher:
                        dot_color = (
                            appearance.disabled_text if not enabled
                            else (appearance.surface if selected else t_accent.accent)
                        )
                        paint_dot(
                            pygame_module, surface, dot_x, pill.centery,
                            dot_d, dot_color, visible,
                            hollow=minimized and not selected,
                        )
                        mark_space = max(18, dot_x - pill.left + dot_d // 2 + 8)
                    elif launcher_unstarted and pill.width >= 48:
                        dot_color = appearance.disabled_text if not enabled else appearance.muted_text
                        paint_dot(
                            pygame_module, surface, dot_x, pill.centery,
                            dot_d, dot_color, visible, hollow=True,
                        )
                        mark_space = max(16, dot_x - pill.left + dot_d // 2 + 7)
                text_left = pill.left + (mark_space if mark_space else max(6, padding))
                text_right = pill.right - max(6, min(12, pill.width // 10))
                if text_right > text_left:
                    active_font = tb_strong if selected else tb_font
                    track = 1 if (text_right - text_left) >= _bounded_text_width(active_font, text.upper(), text_right - text_left, advance) + len(text) else 0
                    paint_tracked_text(
                        pygame_module,
                        surface,
                        active_font,
                        text,
                        foreground,
                        left=text_left,
                        right=text_right,
                        center_y=pill.centery,
                        clip=visible,
                        tracking=track,
                        uppercase=True,
                        bold=selected and (tb_strong is tb_font),
                    )
            elif is_print:
                top_off = 2 if anchor.height >= 10 else 1
                item_top = rect.top + top_off
                item_rect = _WideRect(rect.left, item_top, rect.width, max(1, rect.bottom - item_top))
                item_vis = _bounded_pygame_rect(pygame_module, item_rect, visible)
                inverted = enabled and (selected or is_pressed)
                if item_vis.width > 0 and item_vis.height > 0:
                    if inverted:
                        surface.fill(appearance.border, item_vis)
                    elif hot:
                        surface.fill(appearance.channel, item_vis)
                foreground = (
                    appearance.surface if inverted
                    else appearance.disabled_text if not enabled
                    else appearance.muted_text if (minimized or is_launcher)
                    else appearance.text
                )
                active_font = tb_strong if inverted else tb_font
                label_w = _bounded_text_width(active_font, text, max(1, item_rect.width - 8), advance)
                centered_left = item_rect.left + max(4, (item_rect.width - label_w) // 2)
                text_right = item_rect.right - 4
                styled = inverted and (tb_strong is tb_font) and callable(getattr(active_font, "set_bold", None))
                prior_bold = active_font.get_bold() if styled else False
                if styled:
                    active_font.set_bold(True)
                try:
                    _paint_bounded_text(
                        pygame_module, surface, active_font, text, foreground, item_vis,
                        left=centered_left, right=text_right,
                        top=item_rect.top, bottom=item_rect.bottom, tab_advance=advance,
                    )
                finally:
                    if styled:
                        active_font.set_bold(prior_bold)
            else:
                if appearance.flowing:
                    fill = appearance.accent if selected else appearance.selection if hot else appearance.channel
                    edge = appearance.accent if selected or hot else appearance.border
                    radius = _flow_text_radius(padding - inset_x)
                else:
                    fill = _TEXT_SELECTION if selected else _BUTTON_SURFACE if hot else (26, 33, 44)
                    edge = None
                    radius = 5
                paint_channel(pygame_module, surface, material, fill, radius=radius, border=edge)
                foreground = (
                    appearance.disabled_text if not enabled else appearance.muted_text if minimized
                    else appearance.surface if selected and appearance.flowing else appearance.text
                )
                _paint_bounded_text(
                    pygame_module, surface, tb_font, text, foreground, visible,
                    left=rect.left + max(0, (rect.width - width) // 2), right=rect.right - padding,
                    top=rect.top, bottom=rect.bottom, tab_advance=advance,
                )
            if enabled:
                entries.append(ControlHitTarget(identity, task.kind, _pixel_rect(visible)))
    finally:
        surface.set_clip(prior_clip)
    return entries





def _paint_tabset(
    pygame_module,
    surface,
    font,
    region,
    region_rect,
    draw: TabSetDraw,
    cell_width: int,
    cell_height: int,
    *,
    hovered: ControlIdentity | None,
    pressed: ControlIdentity | None,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    typography: LookTypography | None = None,
) -> list[HitMapEntry]:
    """Lay out generic tabs: the root surface, then enabled TAB targets."""

    anchor, visible_anchor = _semantic_root_rects(
        pygame_module,
        surface,
        region,
        region_rect,
        draw.bounds,
    )
    if visible_anchor.width <= 0 or visible_anchor.height <= 0:
        return []
    console = appearance.is_console
    is_print = appearance.is_print
    tab_font = typography.tab if typography is not None else font
    tab_strong = (
        typography.body_strong
        if (typography is not None and (console or is_print))
        else tab_font
    )
    metrics = _menu_metrics(tab_font, cell_width, cell_height)
    pad_x = max(14, metrics.horizontal_padding + 4)
    accent_triad = pane_accent or appearance.pane_accent(0)
    tab_advance = max(1, _text_width(tab_font, " ") * 4)
    widths = []
    for tab in draw.tabs:
        lw = _bounded_text_width(tab_strong, tab.label, anchor.width, tab_advance)
        sw = _bounded_text_width(tab_font, tab.shortcut, anchor.width, tab_advance)
        width = 2 * pad_x + lw + (metrics.shortcut_gap + sw if tab.shortcut else 0)
        widths.append(max(_font_height(tab_font, cell_height) + 2 * pad_x, width))
    tab_gap = max(10, metrics.gap) if console else (0 if is_print else metrics.gap)
    total_width = sum(widths)
    if widths:
        total_width += tab_gap * (len(widths) - 1)
    natural_layout = total_width <= anchor.width
    root_enabled = bool(draw.state & ControlState.ENABLED)
    targets: list[HitMapEntry] = [
        ControlSurface(
            region.owner_id,
            region.owner_generation,
            draw.control_id,
            _pixel_rect(visible_anchor),
        )
    ]
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(visible_anchor)
        if console:
            surface.fill(appearance.surface, visible_anchor)
        elif is_print:
            surface.fill(appearance.surface, visible_anchor)
            rule_h = 2 if anchor.height >= 14 else 1
            rule = _clipped_python_rect(
                pygame_module, anchor.left, anchor.bottom - rule_h, anchor.right, anchor.bottom, visible_anchor
            )
            if rule is not None:
                surface.fill(appearance.border, rule)
        else:
            surface.fill(appearance.surface, visible_anchor)
            rule = _clipped_python_rect(
                pygame_module, anchor.left, anchor.bottom - 1, anchor.right, anchor.bottom, visible_anchor
            )
            if rule is not None:
                surface.fill(appearance.rule, rule)
        natural_left = anchor.left + (4 if is_print and natural_layout else 0)
        for index, tab in enumerate(draw.tabs):
            if natural_layout:
                tab_rect = _WideRect(
                    natural_left,
                    anchor.top,
                    widths[index],
                    anchor.height,
                )
                natural_left = tab_rect.right + tab_gap
            else:
                tab_left = _partition_edge(
                    anchor.left,
                    anchor.width,
                    index,
                    len(draw.tabs),
                )
                tab_right = _partition_edge(
                    anchor.left,
                    anchor.width,
                    index + 1,
                    len(draw.tabs),
                )
                tab_rect = _WideRect(
                    tab_left,
                    anchor.top,
                    tab_right - tab_left,
                    anchor.height,
                )
            visible_tab = _bounded_pygame_rect(
                pygame_module,
                tab_rect,
                visible_anchor,
            )
            if visible_tab.width <= 0 or visible_tab.height <= 0:
                continue

            identity = _identity(region, tab.control_id)
            effectively_enabled = root_enabled and bool(
                tab.state & ControlState.ENABLED
            )
            is_selected = effectively_enabled and bool(tab.state & ControlState.SELECTED)
            is_hot = effectively_enabled and (
                _matches(identity, hovered) or _matches(identity, pressed)
            )
            fill = _control_surface(
                identity,
                tab.state,
                effectively_enabled=effectively_enabled,
                hovered=hovered,
                pressed=pressed,
            )
            if fill is None:
                fill = _TITLE_IDLE if effectively_enabled else _GRID_UNAVAILABLE
            flowing_selected = appearance.flowing and is_selected
            is_pressed = effectively_enabled and _matches(identity, pressed)
            label_top = tab_rect.top
            label_bottom = tab_rect.bottom
            if console:
                # UIDL <tabs> reserves an extra CELL underline row (3 rows total);
                # seat the pill in the top 2-row control band so it aligns cleanly
                # beside sibling sidebars.
                band_h = (
                    min(tab_rect.height, 2 * cell_height)
                    if draw.bounds.cell_rows >= 3 and cell_height > 0
                    else tab_rect.height
                )
                pill_h = (
                    min(band_h - 6, max(_font_height(tab_font, cell_height) + 12, int(round(cell_height * 1.45))))
                    if band_h >= 24
                    else max(1, band_h - 2)
                )
                pill_top = tab_rect.top + max(0, (band_h - pill_h) // 2)
                pill = _WideRect(
                    tab_rect.left + 1, pill_top, max(1, tab_rect.width - 2), pill_h
                )
                pill_r = pill.height // 2
                label_top, label_bottom = pill.top, pill.bottom
                if is_selected:
                    paint_channel(
                        pygame_module, surface, pill, accent_triad.accent, radius=pill_r,
                    )
                elif is_hot:
                    paint_channel(
                        pygame_module, surface, pill,
                        blend_rgb(accent_triad.accent, appearance.surface, 0.16),
                        radius=pill_r, border=accent_triad.accent, border_width=1.5,
                    )
                else:
                    paint_channel(
                        pygame_module, surface, pill, (0, 0, 0, 0),
                        radius=pill_r, border=appearance.border, border_width=1.5,
                    )
            elif is_print:
                rule_h = 2 if anchor.height >= 14 else 1
                tab_body = _clipped_python_rect(
                    pygame_module, tab_rect.left, tab_rect.top, tab_rect.right,
                    max(tab_rect.top + 1, tab_rect.bottom - rule_h), visible_tab,
                )
                if tab_body is not None:
                    if is_pressed:
                        surface.fill(appearance.border, tab_body)
                    elif is_hot:
                        surface.fill(appearance.channel, tab_body)
                if is_selected:
                    bar_h = min(4, max(2, tab_rect.height // 5))
                    bar = _clipped_python_rect(
                        pygame_module, tab_rect.left, tab_rect.bottom - bar_h,
                        tab_rect.right, tab_rect.bottom, visible_tab,
                    )
                    if bar is not None:
                        surface.fill(appearance.border, bar)
            elif appearance.flowing:
                tab_h = max(metrics.font_height, min(2 * cell_height - 8, tab_rect.height - 6))
                tab_h = min(tab_h, tab_rect.height)
                material = _WideRect(
                    tab_rect.left + 3, tab_rect.centery - tab_h // 2,
                    max(1, tab_rect.width - 6), tab_h,
                )
                _flow_pill(
                    pygame_module, surface, material, appearance,
                    selected=flowing_selected or is_hot, bright=flowing_selected,
                    radius=min(12, pad_x - 3),
                )
            else:
                if is_hot:
                    surface.fill(fill, visible_tab)
                if is_selected:
                    line = _clipped_python_rect(
                        pygame_module, tab_rect.left, tab_rect.bottom - 2,
                        tab_rect.right, tab_rect.bottom, visible_tab,
                    )
                    if line is not None:
                        surface.fill(appearance.info, line)

            # Keep a visible gutter even when a label fills its partition.
            pad = pad_x if natural_layout else max(
                min(4, tab_rect.width // 4),
                min(pad_x, pad_x + (tab_rect.width - widths[index]) // 2),
            )
            inner_left = tab_rect.left + pad
            inner_right = tab_rect.right - pad
            shortcut_width = _bounded_text_width(
                tab_font,
                tab.shortcut,
                max(0, inner_right - inner_left),
                tab_advance,
            )
            shortcut_left = max(inner_left, inner_right - shortcut_width)
            label_right = (
                max(inner_left, shortcut_left - metrics.shortcut_gap)
                if tab.shortcut
                else inner_right
            )
            if console:
                text_color = (
                    appearance.surface if is_selected
                    else appearance.text if is_hot
                    else appearance.secondary_text if effectively_enabled
                    else appearance.disabled_text
                )
                sc_color = (
                    appearance.surface if is_selected
                    else appearance.muted_text if effectively_enabled
                    else appearance.disabled_text
                )
            elif is_print:
                text_color = (
                    appearance.surface if is_pressed
                    else appearance.text if effectively_enabled
                    else appearance.disabled_text
                )
                sc_color = (
                    appearance.surface if is_pressed
                    else appearance.muted_text if effectively_enabled
                    else appearance.disabled_text
                )
            else:
                text_color = (appearance.surface if flowing_selected
                              else appearance.text if is_hot
                              else appearance.info if is_selected
                              else appearance.secondary_text if effectively_enabled else _DISABLED_TEXT)
                sc_color = (
                    appearance.surface if flowing_selected
                    else _MUTED_TEXT if effectively_enabled else _DISABLED_TEXT
                )
            active_tab_font = (
                tab_strong if ((console or is_print) and is_selected) else tab_font
            )
            synth_bold = (
                (is_print or console)
                and is_selected
                and (tab_strong is tab_font)
                and callable(getattr(active_tab_font, "set_bold", None))
            )
            prior_bold = active_tab_font.get_bold() if synth_bold else False
            if synth_bold:
                active_tab_font.set_bold(True)
            try:
                _paint_bounded_text(
                    pygame_module,
                    surface,
                    active_tab_font,
                    tab.label,
                    text_color,
                    visible_tab,
                    left=inner_left,
                    right=label_right,
                    top=label_top,
                    bottom=label_bottom,
                    tab_advance=tab_advance,
                )
            finally:
                if synth_bold:
                    active_tab_font.set_bold(prior_bold)
            if tab.shortcut:
                _paint_bounded_text(
                    pygame_module,
                    surface,
                    tab_font,
                    tab.shortcut,
                    sc_color,
                    visible_tab,
                    left=shortcut_left,
                    right=inner_right,
                    top=label_top,
                    bottom=label_bottom,
                    tab_advance=tab_advance,
                )
            if effectively_enabled:
                targets.append(
                    ControlHitTarget(
                        identity,
                        ControlKind.TAB,
                        _pixel_rect(visible_tab),
                    )
                )

    finally:
        surface.set_clip(prior_clip)
    return targets


def _draw_decoration(pygame_module, surface, slot, color, alpha, y):
    """Draw one clipped source-over decoration without discarding alpha."""
    _alpha_line(
        pygame_module,
        surface,
        (*color, alpha),
        (slot.left, y),
        (slot.right - 1, y),
    )


def _polyline_point(rect, point) -> tuple[int, int]:
    """Map one UNORM32 point to an inclusive pixel center inside rect."""

    width = max(0, rect.width - 1)
    height = max(0, rect.height - 1)
    return (
        rect.left + (point.x * width) // UINT32_MAX,
        rect.top + (point.y * height) // UINT32_MAX,
    )


def _alpha_circle(pygame_module, surface, color, center, radius: int) -> None:
    rgba = tuple(color)
    radius = max(1, radius)
    if len(rgba) == 4 and rgba[3] == 0:
        return
    visible = surface.get_rect().clip(surface.get_clip())
    if visible.width <= 0 or visible.height <= 0:
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    paint = rgba if len(rgba) == 4 else (*rgba[:3], 0xFF)
    radius_squared = radius * radius
    for local_y in range(visible.height):
        dy = visible.top + local_y - center[1]
        remaining = radius_squared - dy * dy
        if remaining < 0:
            continue
        for local_x in range(visible.width):
            dx = visible.left + local_x - center[0]
            if dx * dx <= remaining:
                layer.set_at((local_x, local_y), paint)
    surface.blit(layer, visible)


def _paint_polyline(pygame_module, surface, region, region_rect, draw) -> None:
    object_rect = _object_rect(pygame_module, region, region_rect, draw)
    clip = _bounded_pygame_rect(
        pygame_module,
        object_rect,
        _region_viewport(pygame_module, surface, region, region_rect),
    )
    prior_clip = surface.get_clip()
    clip = clip.clip(prior_clip)
    if clip.width <= 0 or clip.height <= 0 or draw.color.alpha == 0:
        return
    minimum_extent = min(object_rect.width, object_rect.height)
    if minimum_extent <= 0:
        return
    thickness = max(
        1,
        (draw.stroke_width * minimum_extent + UINT32_MAX - 1) // UINT32_MAX,
    )
    points = tuple(_polyline_point(object_rect, point) for point in draw.points)
    segments = list(zip(points, points[1:]))
    if draw.closed:
        segments.append((points[-1], points[0]))
    color = (*_rgb(draw.color), draw.color.alpha)
    try:
        surface.set_clip(clip)
        for start, end in segments:
            _alpha_line(
                pygame_module,
                surface,
                color,
                start,
                end,
                width=thickness,
            )
        # pygame's one-pixel line already supplies its endpoint pixels.  Wider
        # strokes receive explicit round caps and joins so their appearance is
        # independent of the platform line primitive's endpoint convention.
        if thickness > 1:
            radius = thickness // 2
            for point in points:
                _alpha_circle(pygame_module, surface, color, point, radius)
    finally:
        surface.set_clip(prior_clip)


def _object_clip(pygame_module, surface, region, region_rect, draw):
    object_rect = _object_rect(pygame_module, region, region_rect, draw)
    clip = _bounded_pygame_rect(
        pygame_module,
        object_rect,
        _region_viewport(pygame_module, surface, region, region_rect),
    )
    return object_rect, clip


def _image_painted_rect(pygame_module, region, region_rect, draw):
    """The rectangle an IMAGE paints before the viewport clips it: its
    object rectangle, or with ``CLIP`` only the clip's part of it."""

    object_rect = _object_rect(pygame_module, region, region_rect, draw)
    if draw.clip is None:
        return object_rect
    cell_width = region_rect.width // region.logical_cols
    cell_height = region_rect.height // region.logical_rows
    return _WideRect(
        object_rect.left + draw.clip.x * cell_width,
        object_rect.top + draw.clip.y * cell_height,
        draw.clip.cols * cell_width,
        draw.clip.rows * cell_height,
    )


def _pane_chrome_rects(outer, content):
    """Partition the declared frame into four disjoint bands around its hole."""
    return (
        _WideRect(outer.left, outer.top, outer.width, content.top - outer.top),
        _WideRect(outer.left, content.bottom, outer.width, outer.bottom - content.bottom),
        _WideRect(outer.left, content.top, content.left - outer.left, content.height),
        _WideRect(content.right, content.top, outer.right - content.right, content.height),
    )


def _paint_pane(pygame_module, surface, font, region, region_rect, draw, *,
                appearance: Appearance = REFERENCE_APPEARANCE,
                pane_accent: PaneAccent | None = None) -> None:
    """Paint explicit chrome only; CELL and retained content keep their pixels.

    Pane focus is committed guest state. This painter creates no input target,
    reflow, or implicit content clipping. A title without a reserved header
    row remains metadata, as in Desk's edge-to-edge menu layout.
    """
    outer, clip = _object_clip(pygame_module, surface, region, region_rect, draw)
    if clip.width <= 0 or clip.height <= 0:
        return
    cell_w = region_rect.width // region.logical_cols
    cell_h = region_rect.height // region.logical_rows
    content = _bounds_rect(pygame_module, outer, draw.content_bounds, cell_w, cell_h)
    bands = _pane_chrome_rects(outer, content)
    prior_clip = surface.get_clip()
    border = (appearance.accent if draw.focused else appearance.border) if appearance.flowing else (
        _ACCENT[:3] if draw.focused else _COLLECTION_BORDER)
    try:
        if appearance.is_console:
            paint_console_pane(
                pygame_module,
                surface,
                font,
                outer,
                content,
                bands,
                clip,
                draw,
                cell_w,
                cell_h,
                appearance,
                pane_accent or appearance.pane_accent(0),
                wide_rect_cls=_WideRect,
                bounded_rect_fn=_bounded_pygame_rect,
                clipped_rect_fn=_clipped_python_rect,
            )
            return
        if appearance.is_print:
            paint_print_pane(
                pygame_module,
                surface,
                font,
                outer,
                content,
                bands,
                clip,
                draw,
                cell_w,
                cell_h,
                appearance,
                wide_rect_cls=_WideRect,
                bounded_rect_fn=_bounded_pygame_rect,
                clipped_rect_fn=_clipped_python_rect,
                paint_bounded_text_fn=_paint_bounded_text,
                bounded_text_width_fn=_bounded_text_width,
            )
            return
        for band in bands:
            visible = _bounded_pygame_rect(pygame_module, band, clip)
            if visible.width <= 0 or visible.height <= 0:
                continue
            surface.set_clip(visible)
            # Opaque backing replaces legacy border cells even outside a
            # rounded corner. The content hole is never touched or copied.
            surface.fill(appearance.surface if appearance.flowing else _COLLECTION_SURFACE, visible)
            if appearance.flowing:
                paint_channel(
                    pygame_module, surface, outer, appearance.channel,
                    radius=_flow_text_radius(cell_w), border=border,
                    highlight=appearance.highlight,
                )
            else:
                _paint_clipped_border(
                    pygame_module, surface, border, left=outer.left, top=outer.top,
                    right=outer.right, bottom=outer.bottom, width=1, clip=visible,
                )
        if draw.title and draw.content_bounds.cell_y >= 1 and draw.bounds.cell_cols >= 3:
            title = _WideRect(outer.left + cell_w, outer.top,
                              outer.width - 2 * cell_w, cell_h)
            visible_title = _bounded_pygame_rect(pygame_module, title, clip)
            surface.set_clip(visible_title)
            _paint_bounded_text(
                pygame_module, surface, font, draw.title,
                border if draw.focused else _MUTED_TEXT, visible_title,
                left=title.left, right=title.right, top=title.top, bottom=title.bottom,
                tab_advance=max(1, cell_w * 4),
            )
    finally:
        surface.set_clip(prior_clip)


def _paint_status_field(pygame_module, surface, font, region, region_rect, draw, *,
                        control_font=None,
                        appearance: Appearance = REFERENCE_APPEARANCE,
                        pane_accent: PaneAccent | None = None,
                        pane_accents: PaneAccentMap | None = None,
                        typography: LookTypography | None = None) -> None:
    """Keep each status value and its label within their own slots."""
    rect, clip = _object_clip(pygame_module, surface, region, region_rect, draw)
    if clip.width <= 0 or clip.height <= 0:
        return
    cell_w = region_rect.width // region.logical_cols
    split = rect.left + draw.label_cols * cell_w
    console = appearance.is_console
    is_print = appearance.is_print
    ui_font = typography.meta if typography is not None else (control_font or font)
    accent_triad = pane_accent or appearance.pane_accent(0)
    on_taskbar_row = (
        pane_accents is not None
        and pane_accents.taskbar_band is not None
        and region.logical_y + draw.bounds.cell_y == pane_accents.taskbar_band[0]
    )
    has_right_sibling = any(
        isinstance(other, StatusFieldDraw)
        and other is not draw
        and other.bounds.cell_y == draw.bounds.cell_y
        and other.bounds.cell_x >= draw.bounds.cell_right
        for other in region.draws
    )
    has_upper_sibling = any(
        isinstance(other, StatusFieldDraw)
        and other is not draw
        and other.bounds.cell_bottom == draw.bounds.cell_y
        and other.bounds.cell_x < draw.bounds.cell_right
        and other.bounds.cell_right > draw.bounds.cell_x
        for other in region.draws
    )
    region_bottom_row = (
        (region.clip_y + region.clip_rows) if region.clipped else region.logical_rows
    )
    is_bottom_status_row = draw.bounds.cell_bottom >= region_bottom_row
    if console:
        color = console_severity_color(draw.severity, appearance, accent_triad)
        background = appearance.surface
        label_color = appearance.muted_text
    elif is_print:
        color = print_severity_color(draw.severity, appearance)
        background = appearance.surface
        label_color = appearance.muted_text
    else:
        colors = {
            StatusSeverity.NEUTRAL: appearance.secondary_text,
            StatusSeverity.INFO: (143, 199, 245),
            StatusSeverity.SUCCESS: (132, 246, 218),
            StatusSeverity.WARNING: (248, 202, 126),
            StatusSeverity.ERROR: (250, 145, 146),
        }
        color = colors[draw.severity]
        if appearance.flowing:
            background = appearance.selection if draw.emphasized else appearance.channel
        else:
            background = _TEXT_SELECTION if draw.emphasized else _COLLECTION_SURFACE
        label_color = _MUTED_TEXT
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        # These one-row fields can occupy every text slot. Square material
        # leaves the original geometry intact even when there is no padding.
        surface.fill(background, clip)
        if is_print:
            if on_taskbar_row:
                top_h = 2 if rect.height >= 10 else 1
                top_rule = _clipped_python_rect(
                    pygame_module, rect.left, rect.top, rect.right, rect.top + top_h, clip
                )
                if top_rule is not None:
                    surface.fill(appearance.border, top_rule)
            else:
                top_rule = _clipped_python_rect(
                    pygame_module, rect.left, rect.top, rect.right, rect.top + 1, clip
                )
                if top_rule is not None:
                    surface.fill(
                        appearance.rule if has_upper_sibling else appearance.border,
                        top_rule,
                    )
        if draw.emphasized:
            line_h = 2 if (console or is_print) else 1
            em_rect = _clipped_python_rect(
                pygame_module, rect.left, rect.bottom - line_h, rect.right, rect.bottom, clip
            )
            if em_rect is not None:
                surface.fill(accent_triad.accent if console else color, em_rect)
        text_end = rect.left
        left_pad = 0
        if (not console and rect.width >= 6 * cell_w
                and draw.bounds.cell_x == (region.clip_x if region.clipped else 0)):
            left_pad = 12 if is_print else 8
        for is_label, text, left, right, foreground in (
            (True, draw.label, rect.left + left_pad, split, label_color),
            (False, draw.value, max(split, rect.left + left_pad), rect.right, color),
        ):
            inset = max(2, cell_w // 2) if (right - left) > cell_w else 0
            text_right = right - inset
            slot = _WideRect(left, rect.top, text_right - left, rect.height)
            visible = _bounded_pygame_rect(pygame_module, slot, clip)
            if console and is_label and text:
                w = paint_tracked_text(
                    pygame_module, surface, ui_font, text, foreground,
                    left=left, right=text_right, center_y=rect.centery,
                    clip=visible, tracking=1, uppercase=True,
                )
                text_end = max(text_end, w)
            else:
                _paint_bounded_text(
                    pygame_module, surface, ui_font, text, foreground, visible,
                    left=left, right=text_right, top=rect.top, bottom=rect.bottom,
                    tab_advance=max(1, cell_w * 4),
                )
                if text:
                    w = _bounded_text_width(ui_font, text, max(0, text_right - left), max(1, cell_w * 4))
                    text_end = max(text_end, min(text_right, left + w))
        if (
            console
            and not on_taskbar_row
            and not has_right_sibling
            and is_bottom_status_row
            and text_end + 18 < rect.right
        ):
            rule_y = rect.centery
            tail = _clipped_python_rect(
                pygame_module, text_end + 12, rule_y - 1, rect.right - 2, rule_y + 1, clip
            )
            if tail is not None:
                surface.fill(appearance.rule, tail)
    finally:
        surface.set_clip(prior_clip)


def _has_adjacent_scrollbar(
    region,
    bounds,
    orientation: ChromeOrientation,
) -> bool:
    """Return True when an explicit ScrollbarDraw already sits on the edge of BOUNDS."""
    for candidate in region.draws:
        if (
            not isinstance(candidate, ScrollbarDraw)
            or candidate.orientation is not orientation
            or candidate.parent_bounds
        ):
            continue
        cb = candidate.bounds
        if orientation is ChromeOrientation.VERTICAL:
            if (
                cb.cell_x == bounds.cell_right
                and cb.cell_y < bounds.cell_bottom
                and cb.cell_bottom > bounds.cell_y
            ):
                return True
        else:
            if (
                cb.cell_y == bounds.cell_bottom
                and cb.cell_x < bounds.cell_right
                and cb.cell_right > bounds.cell_x
            ):
                return True
    return False


def _scrollbar_thumb_span(
    track_len: int,
    total: int,
    offset: int,
    visible: int,
    min_thumb: int,
) -> tuple[int, int]:
    """Return ``(thumb_offset, thumb_len)`` inside a track of ``track_len`` pixels."""
    if track_len <= 0 or total <= visible or visible <= 0:
        return 0, 0
    floor = min(track_len, max(4, min_thumb))
    thumb_len = max(floor, (track_len * visible + total // 2) // total)
    thumb_len = min(track_len, thumb_len)
    max_off = total - visible
    travel = track_len - thumb_len
    if max_off <= 0 or travel <= 0:
        return 0, thumb_len
    clamped = min(max(0, offset), max_off)
    pos = (travel * clamped + max_off // 2) // max_off
    return pos, thumb_len


def _paint_inline_scrollbar(
    pygame_module,
    surface,
    anchor: _WideRect,
    clip,
    *,
    orientation: ChromeOrientation,
    total: int,
    offset: int,
    visible: int,
    focused: bool,
    cell_w: int,
    cell_h: int,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> None:
    """Paint a slim unobtrusive overlay scrollbar along the inner edge of ANCHOR."""
    if total <= visible or visible <= 0 or anchor.width < 8 or anchor.height < 8:
        return
    inset = 1
    bar = 4 if min(anchor.width, anchor.height) >= 16 else 3
    if orientation is ChromeOrientation.VERTICAL:
        track = _WideRect(
            anchor.right - bar - inset,
            anchor.top + inset,
            bar,
            max(0, anchor.height - 2 * inset),
        )
        pos, length = _scrollbar_thumb_span(
            track.height, total, offset, visible, max(10, cell_h)
        )
        thumb = _WideRect(track.left, track.top + pos, track.width, length)
    else:
        track = _WideRect(
            anchor.left + inset,
            anchor.bottom - bar - inset,
            max(0, anchor.width - 2 * inset),
            bar,
        )
        pos, length = _scrollbar_thumb_span(
            track.width, total, offset, visible, max(10, cell_w * 2)
        )
        thumb = _WideRect(track.left + pos, track.top, length, track.height)
    if track.width <= 0 or track.height <= 0 or thumb.width <= 0 or thumb.height <= 0:
        return
    if appearance.is_console:
        accent_triad = pane_accent or appearance.pane_accent(0)
        track_color = (*appearance.rule, 200)
        thumb_color = accent_triad.accent if focused else appearance.border
    elif appearance.is_print:
        track_color = (*appearance.channel, 255)
        thumb_color = appearance.border if focused else appearance.muted_text
    elif appearance.flowing:
        track_color = (*appearance.channel, 160)
        thumb_color = appearance.accent if focused else appearance.highlight
    else:
        track_color = (26, 33, 44, 170)
        thumb_color = _ACCENT[:3] if focused else (112, 126, 148)
    radius = 0 if appearance.is_print else min(2, bar // 2)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        _rounded_rect(pygame_module, surface, track, track_color, radius=radius)
        _rounded_rect(pygame_module, surface, thumb, thumb_color, radius=radius)
    finally:
        surface.set_clip(prior_clip)


def _paint_scrollbar(
    pygame_module,
    surface,
    region,
    region_rect,
    draw: ScrollbarDraw,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
) -> None:
    """Paint one dedicated SCROLLBAR chrome object with opaque backing."""
    rect, clip = _object_clip(pygame_module, surface, region, region_rect, draw)
    if clip.width <= 0 or clip.height <= 0:
        return
    cell_w = max(1, region_rect.width // region.logical_cols)
    cell_h = max(1, region_rect.height // region.logical_rows)
    if appearance.is_console:
        accent_triad = pane_accent or appearance.pane_accent(0)
        backing = appearance.surface
        track_color = appearance.rule
        thumb_color = accent_triad.accent if draw.focused else appearance.border
    elif appearance.is_print:
        backing = appearance.surface
        track_color = appearance.channel
        thumb_color = appearance.border if draw.focused else appearance.muted_text
    elif appearance.flowing:
        backing = appearance.surface
        track_color = appearance.channel
        thumb_color = appearance.accent if draw.focused else appearance.highlight
    else:
        backing = _COLLECTION_SURFACE
        track_color = (26, 33, 44)
        thumb_color = _ACCENT[:3] if draw.focused else (112, 126, 148)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        surface.fill(backing, clip)
        if draw.orientation is ChromeOrientation.VERTICAL:
            track_w = min(rect.width, max(3, min(6, rect.width - 2)))
            pad = 1 if rect.height > 3 else 0
            track = _WideRect(
                rect.left + (rect.width - track_w) // 2,
                rect.top + pad,
                track_w,
                max(1, rect.height - 2 * pad),
            )
            radius = 0 if appearance.is_print else min(3, track_w // 2)
            _rounded_rect(pygame_module, surface, track, track_color, radius=radius)
            if draw.total > draw.visible > 0:
                pos, length = _scrollbar_thumb_span(
                    track.height, draw.total, draw.offset, draw.visible, max(10, cell_h)
                )
                thumb = _WideRect(track.left, track.top + pos, track.width, length)
                _rounded_rect(pygame_module, surface, thumb, thumb_color, radius=radius)
        else:
            track_h = min(rect.height, max(3, min(6, rect.height - 2)))
            pad = 1 if rect.width > 3 else 0
            track = _WideRect(
                rect.left + pad,
                rect.top + (rect.height - track_h) // 2,
                max(1, rect.width - 2 * pad),
                track_h,
            )
            radius = 0 if appearance.is_print else min(3, track_h // 2)
            _rounded_rect(pygame_module, surface, track, track_color, radius=radius)
            if draw.total > draw.visible > 0:
                pos, length = _scrollbar_thumb_span(
                    track.width, draw.total, draw.offset, draw.visible, max(10, cell_w * 2)
                )
                thumb = _WideRect(track.left + pos, track.top, length, track.height)
                _rounded_rect(pygame_module, surface, thumb, thumb_color, radius=radius)
    finally:
        surface.set_clip(prior_clip)


def _paint_divider(
    pygame_module,
    surface,
    region,
    region_rect,
    draw: DividerDraw,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accent: PaneAccent | None = None,
    pane_accents: PaneAccentMap | None = None,
) -> None:
    """Paint one dedicated DIVIDER hairline with opaque surface backing."""
    rect, clip = _object_clip(pygame_module, surface, region, region_rect, draw)
    if clip.width <= 0 or clip.height <= 0:
        return
    cell_h = max(1, region_rect.height // region.logical_rows)
    on_taskbar_row = (
        pane_accents is not None
        and pane_accents.taskbar_band is not None
        and region.logical_y + draw.bounds.cell_y == pane_accents.taskbar_band[0]
    )
    if appearance.is_console:
        accent_triad = pane_accent or appearance.pane_accent(0)
        backing = appearance.surface
        line_color = accent_triad.mid if draw.emphasized else appearance.rule
    elif appearance.is_print:
        backing = appearance.surface
        line_color = appearance.border if (draw.emphasized or on_taskbar_row) else appearance.rule
    elif appearance.flowing:
        backing = appearance.surface
        line_color = appearance.accent if draw.emphasized else appearance.border
    else:
        backing = _COLLECTION_SURFACE
        line_color = _ACCENT[:3] if draw.emphasized else _COLLECTION_BORDER
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        surface.fill(backing, clip)
        if appearance.is_print and on_taskbar_row:
            cap_h = 2 if rect.height >= 10 else 1
            cap = _clipped_python_rect(
                pygame_module, rect.left, rect.top, rect.right, rect.top + cap_h, clip
            )
            if cap is not None:
                surface.fill(appearance.border, cap)
        if draw.orientation is ChromeOrientation.VERTICAL:
            cx = rect.left + rect.width // 2
            pad = min(3, max(0, (rect.height - 4) // 2)) if rect.height <= cell_h else 0
            line = _clipped_python_rect(
                pygame_module, cx, rect.top + pad, cx + 1, rect.bottom - pad, clip
            )
        else:
            cy = rect.top + rect.height // 2
            line = _clipped_python_rect(
                pygame_module, rect.left, cy, rect.right, cy + 1, clip
            )
        if line is not None:
            surface.fill(line_color, line)
    finally:
        surface.set_clip(prior_clip)


def _paint_readout(pygame_module, surface, font, region, region_rect, draw, *, appearance: Appearance = REFERENCE_APPEARANCE) -> None:
    object_rect, clip = _object_clip(
        pygame_module, surface, region, region_rect, draw
    )
    if clip.width <= 0 or clip.height <= 0:
        return
    padding = min(
        max(1, min(object_rect.width, object_rect.height) // 10),
        object_rect.width // 2,
    )
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        if appearance.flowing:
            background = (*_rgb(draw.background), draw.background.alpha)
            paint_channel(
                pygame_module, surface, object_rect, background,
                radius=_flow_text_radius(padding),
                border=(*(min(255, channel + 18) for channel in background[:3]), background[3]),
            )
        else:
            _rounded_rect(
                pygame_module,
                surface,
                object_rect,
                (*_rgb(draw.background), draw.background.alpha),
                radius=0,
            )
        if not draw.text or draw.foreground.alpha == 0:
            return
        left = object_rect.left + padding
        right = object_rect.right - padding
        available = max(0, right - left)
        tab_advance = max(1, _font_height(font, object_rect.height) * 2)
        text_width = _bounded_text_width(font, draw.text, available, tab_advance)
        if text_width <= available:
            left = right - text_width
        _paint_bounded_text(
            pygame_module,
            surface,
            font,
            draw.text,
            (*_rgb(draw.foreground), draw.foreground.alpha),
            clip,
            left=left,
            right=right,
            top=object_rect.top,
            bottom=object_rect.bottom,
            tab_advance=tab_advance,
        )
    finally:
        surface.set_clip(prior_clip)


def _contrast_rgba(color) -> tuple[int, int, int, int]:
    luminance = 299 * color.red + 587 * color.green + 114 * color.blue
    channel = 0 if luminance >= 128_000 else 255
    return channel, channel, channel, 255


def _paint_meter(pygame_module, surface, font, region, region_rect, draw, *, appearance: Appearance = REFERENCE_APPEARANCE) -> None:
    object_rect, clip = _object_clip(
        pygame_module, surface, region, region_rect, draw
    )
    if clip.width <= 0 or clip.height <= 0:
        return
    padding = min(
        max(1, min(object_rect.width, object_rect.height) // 10),
        object_rect.width // 2,
    )
    radius = (_flow_text_radius(padding) if draw.show_value
              else min(object_rect.width, object_rect.height) // 2)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        background = (*_rgb(draw.background), draw.background.alpha)
        foreground = (*_rgb(draw.foreground), draw.foreground.alpha)
        if appearance.flowing:
            paint_channel(
                pygame_module, surface, object_rect, background,
                radius=radius,
                border=(*(min(255, channel + 18) for channel in background[:3]), background[3]),
            )
        else:
            _rounded_rect(
                pygame_module,
                surface,
                object_rect,
                background,
                radius=0,
            )
        span = draw.maximum - draw.minimum
        progress = draw.value - draw.minimum
        extent = object_rect.height if draw.vertical else object_rect.width
        filled = (progress * extent) // span
        if draw.value == draw.maximum:
            filled = extent
        if filled:
            if draw.vertical:
                fill_rect = _WideRect(
                    object_rect.left,
                    object_rect.bottom - filled,
                    object_rect.width,
                    filled,
                )
            else:
                fill_rect = _WideRect(
                    object_rect.left,
                    object_rect.top,
                    filled,
                    object_rect.height,
                )
            if appearance.flowing:
                paint_channel(pygame_module, surface, fill_rect, foreground,
                              radius=radius)
            else:
                _rounded_rect(
                    pygame_module,
                    surface,
                    fill_rect,
                    foreground,
                    radius=0,
                )
        if draw.show_value:
            text = str(draw.value)
            center_covered = (
                filled * 2 >= extent if not draw.vertical else filled * 2 > extent
            )
            base = draw.foreground if center_covered else draw.background
            text_color = _contrast_rgba(base)
            left = object_rect.left + padding
            right = object_rect.right - padding
            available = max(0, right - left)
            tab_advance = max(1, _font_height(font, object_rect.height) * 2)
            text_width = _bounded_text_width(font, text, available, tab_advance)
            if text_width <= available:
                left += (available - text_width) // 2
                right = left + text_width
            _paint_bounded_text(
                pygame_module,
                surface,
                font,
                text,
                text_color,
                clip,
                left=left,
                right=right,
                top=object_rect.top,
                bottom=object_rect.bottom,
                tab_advance=tab_advance,
            )
    finally:
        surface.set_clip(prior_clip)


def _paint_status(pygame_module, surface, region, region_rect, draw, *, appearance: Appearance = REFERENCE_APPEARANCE) -> None:
    object_rect, clip = _object_clip(
        pygame_module, surface, region, region_rect, draw
    )
    if clip.width <= 0 or clip.height <= 0:
        return
    color = draw.active if draw.value else draw.inactive
    if color.alpha == 0:
        return
    side = min(object_rect.width, object_rect.height)
    if side <= 0:
        return
    shape = _WideRect(
        object_rect.left + (object_rect.width - side) // 2,
        object_rect.top + (object_rect.height - side) // 2,
        side,
        side,
    )
    visible = _bounded_pygame_rect(pygame_module, shape, clip)
    if visible.width <= 0 or visible.height <= 0:
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    rgba = (*_rgb(color), color.alpha)
    center_x2 = shape.left * 2 + shape.width
    center_y2 = shape.top * 2 + shape.height
    radius2 = side
    for local_y in range(visible.height):
        pixel_y2 = (visible.top + local_y) * 2 + 1
        dy = abs(pixel_y2 - center_y2)
        for local_x in range(visible.width):
            pixel_x2 = (visible.left + local_x) * 2 + 1
            dx = abs(pixel_x2 - center_x2)
            if draw.shape == 0:
                painted = dx * dx + dy * dy <= radius2 * radius2
            elif draw.shape == 1:
                painted = True
            else:
                painted = dx + dy <= radius2
            if painted:
                layer.set_at((local_x, local_y), rgba)
    surface.blit(layer, visible)


def _series_value_y(rect, value: int, minimum: int, maximum: int) -> int:
    clamped = min(max(value, minimum), maximum)
    extent = max(0, rect.height - 1)
    return rect.bottom - 1 - ((clamped - minimum) * extent) // (maximum - minimum)


def _series_points(rect, samples, minimum: int, maximum: int) -> tuple[tuple[int, int], ...]:
    if not samples:
        return ()
    if len(samples) == 1:
        x_positions = (rect.left + max(0, rect.width - 1) // 2,)
    else:
        first = samples[0].timestamp_us
        timestamp_span = samples[-1].timestamp_us - first
        extent = max(0, rect.width - 1)
        x_positions = tuple(
            rect.left + ((sample.timestamp_us - first) * extent) // timestamp_span
            for sample in samples
        )
    return tuple(
        (x, _series_value_y(rect, sample.value, minimum, maximum))
        for x, sample in zip(x_positions, samples)
    )


def _alpha_polygon(pygame_module, surface, color, points) -> None:
    rgba = tuple(color)
    if not points or (len(rgba) == 4 and rgba[3] == 0):
        return
    visible = surface.get_rect().clip(surface.get_clip())
    if visible.width <= 0 or visible.height <= 0:
        return

    polygon = list(points)

    def intersect(start, end, axis, edge):
        delta = end[axis] - start[axis]
        if delta == 0:
            return start
        other = 1 - axis
        other_value = start[other] + (
            (end[other] - start[other]) * (edge - start[axis]) // delta
        )
        return (edge, other_value) if axis == 0 else (other_value, edge)

    for axis, edge, keep_greater in (
        (0, visible.left, True),
        (0, visible.right - 1, False),
        (1, visible.top, True),
        (1, visible.bottom - 1, False),
    ):
        if not polygon:
            return
        output = []
        prior = polygon[-1]
        prior_inside = prior[axis] >= edge if keep_greater else prior[axis] <= edge
        for current in polygon:
            current_inside = (
                current[axis] >= edge if keep_greater else current[axis] <= edge
            )
            if current_inside != prior_inside:
                output.append(intersect(prior, current, axis, edge))
            if current_inside:
                output.append(current)
            prior, prior_inside = current, current_inside
        polygon = output
    if len(polygon) < 3:
        return
    if len(rgba) != 4 or rgba[3] == 0xFF:
        pygame_module.draw.polygon(surface, rgba[:3], polygon)
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    pygame_module.draw.polygon(
        layer,
        rgba,
        tuple(
            (point[0] - visible.left, point[1] - visible.top)
            for point in polygon
        ),
    )
    surface.blit(layer, visible)


def _paint_plot(pygame_module, surface, region, region_rect, draw, samples) -> None:
    object_rect, clip = _object_clip(
        pygame_module, surface, region, region_rect, draw
    )
    if clip.width <= 0 or clip.height <= 0 or not samples:
        return
    points = _series_points(object_rect, samples, draw.minimum, draw.maximum)
    line = (*_rgb(draw.line), draw.line.alpha)
    fill = (*_rgb(draw.fill), draw.fill.alpha)
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        if draw.fill_to_minimum and draw.fill.alpha:
            baseline = object_rect.bottom - 1
            if len(points) == 1:
                _alpha_line(
                    pygame_module,
                    surface,
                    fill,
                    points[0],
                    (points[0][0], baseline),
                )
            else:
                _alpha_polygon(
                    pygame_module,
                    surface,
                    fill,
                    ((points[0][0], baseline), *points, (points[-1][0], baseline)),
                )
        for start, end in zip(points, points[1:]):
            _alpha_line(pygame_module, surface, line, start, end)
        if draw.draw_points or len(points) == 1:
            for point in points:
                _alpha_circle(pygame_module, surface, line, point, 1)
    finally:
        surface.set_clip(prior_clip)


def _paint_waveform(
    pygame_module,
    surface,
    region,
    region_rect,
    draw,
    samples,
) -> None:
    object_rect, clip = _object_clip(
        pygame_module, surface, region, region_rect, draw
    )
    if clip.width <= 0 or clip.height <= 0:
        return
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(clip)
        if draw.draw_zero_line and draw.zero_line.alpha:
            y = _series_value_y(
                object_rect,
                draw.zero_value,
                draw.minimum,
                draw.maximum,
            )
            _alpha_line(
                pygame_module,
                surface,
                (*_rgb(draw.zero_line), draw.zero_line.alpha),
                (object_rect.left, y),
                (object_rect.right - 1, y),
            )
        points = _series_points(object_rect, samples, draw.minimum, draw.maximum)
        trace = (*_rgb(draw.trace), draw.trace.alpha)
        for start, end in zip(points, points[1:]):
            _alpha_line(pygame_module, surface, trace, start, end)
        if len(points) == 1:
            _alpha_circle(pygame_module, surface, trace, points[0], 1)
    finally:
        surface.set_clip(prior_clip)


def _glyph_raster(pygame_module, font, codepoint: str, color, alpha: int):
    """Rasterize one glyph: (surface, has_ink, width, height)."""

    glyph = font.render(codepoint, True, color)
    if alpha != 0xFF:
        glyph = glyph.copy()
        glyph.fill(
            (255, 255, 255, alpha),
            special_flags=pygame_module.BLEND_RGBA_MULT,
        )
    ink = glyph.get_bounding_rect()
    return (glyph, ink.width > 0 and ink.height > 0, *glyph.get_size())


_GLYPH_SLOTS: dict[str, tuple[tuple[tuple[str, int, int], ...], int]] = {}
_GLYPH_SLOTS_LIMIT = 4096


def _glyph_slots(text: str):
    """A GLYPH_RUN's characters as (character, first slot, slots), and the
    slot count (APT-1-TEXT Section 10).  A character takes ``W(c)`` equal
    slots, so a wide one spans two and one of width 0 draws nothing."""

    if text.isascii():
        return zip(text, range(len(text)), repeat(1)), len(text)
    cached = _GLYPH_SLOTS.get(text)
    if cached is None:
        slots = []
        total = 0
        for character in text_rules.characters(text):
            width = text_rules.char_width(character)
            slots.append((character, total, width))
            total += width
        cached = (tuple(slots), total)
        if len(_GLYPH_SLOTS) >= _GLYPH_SLOTS_LIMIT:
            _GLYPH_SLOTS.clear()
        _GLYPH_SLOTS[text] = cached
    return cached


def _batched_glyph_blits(
    pygame_module, font, text: str, rasters: dict, color, alpha: int,
    object_rect, clip, bold: bool,
):
    """Blit entries for one undecorated run, each cropped to its own slot.

    Every entry is the source crop and position that _blit_bounded_surface
    uses for that glyph under its slot's clip, so blitting them together
    paints the same pixels as the per-slot path.  Slots partition the run,
    so their order cannot matter.
    """
    slots, count = _glyph_slots(text)
    run_left = object_rect.left
    run_width = object_rect.width
    top = object_rect.top
    clip_left = clip.left
    clip_right = clip.right
    crop_top = max(top, clip.top)
    crop_bottom = min(top + object_rect.height, clip.bottom)
    blits = []
    if crop_top >= crop_bottom:
        return blits
    offsets = (0, 1) if bold else (0,)
    # A raster without ink paints nothing here.  Once this run's space proves
    # inkless, later spaces are skipped before any slot arithmetic.  Glyphs
    # are still rasterized in text order, exactly as the per-slot path does.
    inkless_space = False
    for codepoint, index, width in slots:
        if inkless_space and codepoint == " " or not width:
            continue
        left = run_left + (index * run_width) // count
        right = run_left + ((index + width) * run_width) // count
        if left >= right or right <= clip_left or left >= clip_right:
            continue
        raster = rasters.get(codepoint)
        if raster is None:
            raster = _glyph_raster(pygame_module, font, codepoint, color, alpha)
            rasters[codepoint] = raster
        glyph, has_ink, width, height = raster
        if not has_ink:
            if codepoint == " ":
                inkless_space = True
            continue
        paint_bottom = min(top + height, crop_bottom)
        if crop_top >= paint_bottom:
            continue
        crop_left = max(left, clip_left)
        crop_right = min(right, clip_right)
        for offset in offsets:
            x = left + offset
            paint_left = max(x, crop_left)
            paint_right = min(x + width, crop_right)
            if paint_left < paint_right:
                blits.append((
                    glyph,
                    (paint_left, crop_top),
                    (paint_left - x, crop_top - top,
                     paint_right - paint_left, paint_bottom - crop_top),
                ))
    return blits


def _paint_glyph_run(pygame_module, surface, font, region, region_rect, draw, glyphs):
    object_rect = _object_rect(pygame_module, region, region_rect, draw)
    clip = _bounded_pygame_rect(
        pygame_module,
        object_rect,
        _region_viewport(pygame_module, surface, region, region_rect),
    )
    prior_clip = surface.get_clip()
    clip = clip.clip(prior_clip)
    if clip.width <= 0 or clip.height <= 0:
        return
    foreground, background = draw.foreground, draw.background
    if draw.attributes & ATTR_REVERSE:
        foreground, background = background, foreground
    try:
        surface.set_clip(clip)
        if background.alpha == 0xFF:
            surface.fill(_rgb(background), clip)
        elif background.alpha:
            _rounded_rect(
                pygame_module,
                surface,
                object_rect,
                (*_rgb(background), background.alpha),
                radius=0,
            )
        slots, count = _glyph_slots(draw.text)
        if not count or foreground.alpha == 0:
            return
        color = _rgb(foreground)
        if draw.attributes & ATTR_DIM:
            color = tuple(channel // 2 for channel in color)
        italic = bool(draw.attributes & ATTR_ITALIC)
        prior_italic = None
        set_italic = None
        if italic:
            get_italic = getattr(font, "get_italic", None)
            set_italic = getattr(font, "set_italic", None)
            if not callable(get_italic) or not callable(set_italic):
                raise TypeError("font must support italic GLYPH_RUN rendering")
            prior_italic = bool(get_italic())
            set_italic(True)
        # The cache belongs to this composition and its one glyph font.
        # Italic is the only font state this painter changes, and each run
        # restores it. Opacity belongs in the key because cached surfaces must
        # remain immutable after rasterization.
        rasters = glyphs.setdefault((color, foreground.alpha, italic), {})
        decorated = draw.attributes & (ATTR_UNDERLINE | ATTR_STRIKE)
        try:
            batched = None
            if not decorated:
                batched = _batched_glyph_blits(
                    pygame_module,
                    font,
                    draw.text,
                    rasters,
                    color,
                    foreground.alpha,
                    object_rect,
                    clip,
                    bool(draw.attributes & ATTR_BOLD),
                )
            if batched is not None:
                if batched:
                    surface.blits(batched, doreturn=False)
                return
            for codepoint, index, width in slots:
                if not width:
                    continue
                left = object_rect.left + (index * object_rect.width) // count
                right = object_rect.left + ((index + width) * object_rect.width) // count
                if left >= right or right <= clip.left or left >= clip.right:
                    continue
                raster = rasters.get(codepoint)
                if raster is None:
                    raster = _glyph_raster(
                        pygame_module, font, codepoint, color, foreground.alpha
                    )
                    rasters[codepoint] = raster
                glyph, has_ink, _width, _height = raster
                # Empty ink still occupies its slot and can have decorations.
                # Inspect the actual raster: a custom font may paint spaces.
                if not has_ink and not decorated:
                    continue
                slot = _WideRect(
                    left,
                    object_rect.top,
                    right - left,
                    object_rect.height,
                )
                slot_clip = _bounded_pygame_rect(
                    pygame_module,
                    slot,
                    clip,
                )
                if slot_clip.width <= 0 or slot_clip.height <= 0:
                    continue
                surface.set_clip(slot_clip)
                # A glyph run uses the same cell origin as the mandatory CELL
                # renderer.  Every glyph and decoration is clipped to its own
                # equal slot, so font overhang cannot alter an adjacent cell.
                if has_ink:
                    _blit_bounded_surface(
                        pygame_module,
                        surface,
                        glyph,
                        slot.left,
                        slot.top,
                        slot_clip,
                    )
                    if draw.attributes & ATTR_BOLD:
                        _blit_bounded_surface(
                            pygame_module,
                            surface,
                            glyph,
                            slot.left + 1,
                            slot.top,
                            slot_clip,
                        )
                if draw.attributes & ATTR_UNDERLINE:
                    _draw_decoration(
                        pygame_module,
                        surface,
                        slot,
                        color,
                        foreground.alpha,
                        slot.bottom - 1,
                    )
                if draw.attributes & ATTR_STRIKE:
                    _draw_decoration(
                        pygame_module,
                        surface,
                        slot,
                        color,
                        foreground.alpha,
                        slot.top + slot.height // 2,
                    )
        finally:
            if set_italic is not None:
                set_italic(prior_italic)
    finally:
        surface.set_clip(prior_clip)


def _optional_identity(name: str, value) -> ControlIdentity | None:
    if value is not None and not isinstance(value, ControlIdentity):
        raise TypeError(f"{name} must be ControlIdentity or None")
    return value


def _preflight_image_surfaces(
    pygame_module,
    plane: RetainedDrawPlane,
    resource_surfaces: Mapping[ImageSurfaceKey, object] | None,
) -> dict[tuple[int, int, int], object]:
    """Resolve every visible IMAGE before the destination can be mutated.

    The public mapping is offer-scoped and keyed by the full immutable
    :attr:`ImageResourceManifest.key`.  The returned authority-keyed dictionary
    is a private convenience for region-local draw lookup; callers cannot use
    that shorter key to bypass manifest metadata.
    """

    if resource_surfaces is None:
        surfaces: Mapping[ImageSurfaceKey, object] = {}
    elif isinstance(resource_surfaces, Mapping):
        surfaces = resource_surfaces
    else:
        raise TypeError("resource_surfaces must be a mapping or None")

    manifests = {manifest.resource_key: manifest for manifest in plane.resources}
    resolved: dict[tuple[int, int, int], object] = {}
    for resource_key, manifest in manifests.items():
        if not isinstance(manifest, ImageResourceManifest):
            raise TypeError("draw plane contains an invalid IMAGE resource manifest")
        try:
            source = surfaces[manifest.key]
        except KeyError as exc:
            raise ValueError(
                "visible IMAGE has no exact resource surface"
            ) from exc
        get_size = getattr(source, "get_size", None)
        if not callable(get_size):
            raise TypeError("IMAGE resource surface has no get_size operation")
        try:
            size = tuple(get_size())
        except (TypeError, ValueError) as exc:
            raise TypeError("IMAGE resource surface size is invalid") from exc
        if len(size) != 2:
            raise TypeError("IMAGE resource surface size must have two axes")
        width = _integer("IMAGE surface width", size[0], minimum=1)
        height = _integer("IMAGE surface height", size[1], minimum=1)
        if (width, height) != (manifest.width, manifest.height):
            raise ValueError(
                "IMAGE resource surface dimensions do not match its manifest"
            )
        if not callable(getattr(source, "get_at", None)):
            raise TypeError(
                "IMAGE resource surface lacks immutable bounded-sampling operations"
            )
        resolved[resource_key] = source

    for region in plane.regions:
        for draw in region.draws:
            if not isinstance(draw, ImageDraw):
                continue
            resource_key = (
                region.owner_id,
                region.owner_generation,
                draw.resource_id,
            )
            if resource_key not in resolved:
                raise ValueError("visible IMAGE has no exact resource manifest")

    return resolved


def _image_fit_geometry(fit: ImageFit, source_size, object_rect):
    """Return a bounded source crop, target size, and centered destination."""

    destination_width = object_rect.width
    destination_height = object_rect.height
    if destination_width <= 0 or destination_height <= 0:
        return None
    source_width, source_height = source_size
    source_crop = None

    if fit is ImageFit.STRETCH:
        target_width = destination_width
        target_height = destination_height
    elif fit is ImageFit.CONTAIN:
        if destination_width * source_height <= destination_height * source_width:
            target_width = destination_width
            target_height = max(
                1,
                (source_height * destination_width) // source_width,
            )
        else:
            target_height = destination_height
            target_width = max(
                1,
                (source_width * destination_height) // source_height,
            )
    elif fit is ImageFit.COVER:
        # Crop the immutable source before scaling.  Scaling the entire source
        # to its cover extent can make the off-object axis arbitrarily large
        # for legal extreme aspect ratios.  The cropped input and scaled output
        # are both bounded by the source resource and destination object.
        if source_width * destination_height > source_height * destination_width:
            crop_width = max(
                1,
                min(
                    source_width,
                    (
                        source_height * destination_width
                        + destination_height
                        - 1
                    )
                    // destination_height,
                ),
            )
            crop_height = source_height
        else:
            crop_width = source_width
            crop_height = max(
                1,
                min(
                    source_height,
                    (
                        source_width * destination_height
                        + destination_width
                        - 1
                    )
                    // destination_width,
                ),
            )
        crop_x = (source_width - crop_width) // 2
        crop_y = (source_height - crop_height) // 2
        if (crop_width, crop_height) != (source_width, source_height):
            source_crop = (crop_x, crop_y, crop_width, crop_height)
        target_width = destination_width
        target_height = destination_height
    else:  # ImageDraw already validates this; retain a local fail-closed guard.
        raise TypeError("IMAGE draw has an unsupported fit")

    if target_width <= destination_width:
        target_x = object_rect.left + (destination_width - target_width) // 2
    else:
        target_x = object_rect.left - (target_width - destination_width) // 2
    if target_height <= destination_height:
        target_y = object_rect.top + (destination_height - target_height) // 2
    else:
        target_y = object_rect.top - (target_height - destination_height) // 2
    return source_crop, (target_width, target_height), (target_x, target_y)


def _paint_image(
    pygame_module,
    surface,
    region,
    region_rect,
    draw: ImageDraw,
    source,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
) -> None:
    """Scale and composite one immutable cached resource without mutating it.

    A BACKDROP image first fills its whole clipped rectangle with the
    appearance's surface colour, so letterbox bars and transparent pixels
    never show the CELL plane beneath.  Opacity does not apply to it.  With
    a CLIP, the picture is fitted to the whole object rectangle, and it and
    the backdrop are painted only inside the clip.
    """

    object_rect, clip = _object_clip(
        pygame_module,
        surface,
        region,
        region_rect,
        draw,
    )
    if draw.clip is not None:
        clip = _bounded_pygame_rect(
            pygame_module, _image_painted_rect(pygame_module, region, region_rect, draw), clip
        )
    if clip.width <= 0 or clip.height <= 0:
        return
    if draw.backdrop:
        surface.fill(appearance.surface, clip)
    if draw.opacity == 0:
        return
    geometry = _image_fit_geometry(draw.fit, source.get_size(), object_rect)
    if geometry is None:
        return
    source_crop, target_size, target_position = geometry
    target = _WideRect(*target_position, *target_size)
    visible = _bounded_pygame_rect(pygame_module, target, clip)
    if visible.width <= 0 or visible.height <= 0:
        return
    source_width, source_height = source.get_size()
    if source_crop is None:
        source_x = source_y = 0
        sampled_width, sampled_height = source_width, source_height
    else:
        source_x, source_y, sampled_width, sampled_height = source_crop

    surface_width, surface_height = surface.get_size()
    if target.width <= 2 * surface_width and target.height <= 2 * surface_height:
        # A picture on screen is scaled smoothly, averaging as it shrinks
        # and interpolating as it grows, and drawn one pixel per pixel when
        # its size already fits.
        sampled = source.subsurface(
            pygame_module.Rect(source_x, source_y, sampled_width, sampled_height)
        )
        blend = 0
        if (target.width, target.height) == (sampled_width, sampled_height):
            image = sampled
        else:
            if sampled.get_flags() & pygame_module.SRCALPHA:
                # Scale premultiplied, so a transparent pixel lends no colour
                # to the edge it is averaged into.
                sampled = sampled.premul_alpha()
                blend = pygame_module.BLEND_PREMULTIPLIED
            image = pygame_module.transform.smoothscale(
                sampled, (target.width, target.height)
            )
        part = image.subsurface(
            pygame_module.Rect(
                visible.left - target.left,
                visible.top - target.top,
                visible.width,
                visible.height,
            )
        )
        if draw.opacity != 0xFF:
            # Premultiplied colour fades with its alpha.
            colour = draw.opacity if blend else 0xFF
            part = part.copy()
            part.fill(
                (colour, colour, colour, draw.opacity),
                special_flags=pygame_module.BLEND_RGBA_MULT,
            )
        surface.blit(part, visible, special_flags=blend)
        return

    # Sample only physically visible pixels.  A legal offscreen CELL_RECT32
    # may have a multi-billion-cell extent; scaling an intermediate to that
    # logical size would turn clipping into an allocation attack.
    image = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    for target_y in range(visible.height):
        logical_y = visible.top + target_y - target.top
        sample_y = source_y + min(
            sampled_height - 1,
            (logical_y * sampled_height) // target.height,
        )
        for target_x in range(visible.width):
            logical_x = visible.left + target_x - target.left
            sample_x = source_x + min(
                sampled_width - 1,
                (logical_x * sampled_width) // target.width,
            )
            pixel = tuple(source.get_at((sample_x, sample_y)))
            if len(pixel) == 3:
                pixel = (*pixel, 0xFF)
            if draw.opacity != 0xFF:
                pixel = (*pixel[:3], (pixel[3] * draw.opacity) // 0xFF)
            image.set_at((target_x, target_y), pixel)
    surface.blit(image, visible)


class _FullSurfaceBounds:
    """The full-surface rect and clip a fresh composition starts from."""

    def __init__(self, pygame_module, width: int, height: int) -> None:
        self._rect = pygame_module.Rect(0, 0, width, height)

    def get_rect(self):
        return self._rect.copy()

    def get_clip(self):
        return self._rect.copy()


def opaque_cell_coverage(
    pygame_module,
    plane: RetainedDrawPlane,
    cols: int,
    rows: int,
    cell_width: int,
    cell_height: int,
) -> bytearray:
    """Mark each CELL cell whose pixels an opaque retained fill will overwrite.

    Returns one byte per cell, row-major, set when the complete cell box lies
    inside the opaque background fill of a GLYPH_RUN, or the backdrop of a
    BACKDROP IMAGE, in PLANE.  Both painters fill their whole clipped
    rectangle before drawing anything else in it, so every earlier pixel
    inside the fill, including all CELL pixels, is replaced.  The rectangle is
    computed with the painter's own object, viewport and clip rules on the
    full-surface clip that composition starts with.  Translucent, partial and
    other draws never count, so CELL still paints everything they may reveal.
    """
    if not isinstance(plane, RetainedDrawPlane):
        raise TypeError("plane must be RetainedDrawPlane")
    cols = _integer("cols", cols, minimum=0)
    rows = _integer("rows", rows, minimum=0)
    cell_w = _integer("cell_width", cell_width, minimum=1)
    cell_h = _integer("cell_height", cell_height, minimum=1)
    covered = bytearray(cols * rows)
    bounds = None
    for region in plane.regions:
        region_rect = _WideRect(
            region.logical_x * cell_w,
            region.logical_y * cell_h,
            region.logical_cols * cell_w,
            region.logical_rows * cell_h,
        )
        viewport = None
        if region.ground:
            if bounds is None:
                bounds = _FullSurfaceBounds(
                    pygame_module, cols * cell_w, rows * cell_h
                )
            viewport = _region_viewport(pygame_module, bounds, region, region_rect)
            first_col = -(-viewport.left // cell_w)
            end_col = min(cols, viewport.right // cell_w)
            first_row = -(-viewport.top // cell_h)
            end_row = min(rows, viewport.bottom // cell_h)
            if first_col < end_col and first_row < end_row:
                span = b"\x01" * (end_col - first_col)
                for row in range(first_row, end_row):
                    start = row * cols + first_col
                    covered[start : start + len(span)] = span
            continue
        for draw in region.draws:
            if isinstance(draw, ImageDraw):
                if not draw.backdrop:
                    continue
            elif isinstance(draw, GlyphRunDraw):
                background = (
                    draw.foreground
                    if draw.attributes & ATTR_REVERSE
                    else draw.background
                )
                if background.alpha != 0xFF:
                    continue
            else:
                continue
            if viewport is None:
                if bounds is None:
                    bounds = _FullSurfaceBounds(
                        pygame_module, cols * cell_w, rows * cell_h
                    )
                viewport = _region_viewport(pygame_module, bounds, region, region_rect)
            painted = (
                _image_painted_rect(pygame_module, region, region_rect, draw)
                if isinstance(draw, ImageDraw)
                else _object_rect(pygame_module, region, region_rect, draw)
            )
            fill = _bounded_pygame_rect(pygame_module, painted, viewport)
            first_col = -(-fill.left // cell_w)
            end_col = min(cols, fill.right // cell_w)
            first_row = -(-fill.top // cell_h)
            end_row = min(rows, fill.bottom // cell_h)
            if first_col >= end_col or first_row >= end_row:
                continue
            span = b"\x01" * (end_col - first_col)
            for row in range(first_row, end_row):
                start = row * cols + first_col
                covered[start : start + len(span)] = span
    return covered


def _paint_draw(
    pygame_module,
    surface,
    font,
    control_font,
    region,
    region_rect,
    draw,
    cell_w: int,
    cell_h: int,
    glyphs: dict,
    image_surfaces,
    series_by_key,
    hovered,
    pressed,
    hit_entries: list,
    region_popups: list,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accents: PaneAccentMap | None = None,
    typography: LookTypography | None = None,
) -> None:
    """Paint one draw, adding its hit entries and the popups it opens."""
    region_accent = (
        pane_accents.for_region(region, appearance)
        if pane_accents is not None else appearance.pane_accent(0)
    )

    if isinstance(draw, GlyphRunDraw):
        _paint_glyph_run(
            pygame_module,
            surface,
            font,
            region,
            region_rect,
            draw,
            glyphs,
        )
    elif isinstance(draw, PolylineDraw):
        _paint_polyline(
            pygame_module,
            surface,
            region,
            region_rect,
            draw,
        )
    elif isinstance(draw, ImageDraw):
        _paint_image(
            pygame_module,
            surface,
            region,
            region_rect,
            draw,
            image_surfaces[
                (
                    region.owner_id,
                    region.owner_generation,
                    draw.resource_id,
                )
            ],
            appearance=appearance,
        )
    elif isinstance(draw, PaneDraw):
        pane_accent = (
            pane_accents.for_pane(region, draw, appearance)
            if pane_accents is not None else appearance.pane_accent(0)
        )
        pane_title_font = (
            typography.title
            if (typography is not None and (appearance.is_console or appearance.is_print))
            else control_font
        )
        _paint_pane(
            pygame_module, surface, pane_title_font, region, region_rect, draw,
            appearance=appearance, pane_accent=pane_accent,
        )
    elif isinstance(draw, ReadoutDraw):
        _paint_readout(
            pygame_module,
            surface,
            font,
            region,
            region_rect,
            draw,
            appearance=appearance,
        )
    elif isinstance(draw, StatusFieldDraw):
        _paint_status_field(
            pygame_module, surface, font, region, region_rect, draw,
            control_font=control_font,
            appearance=appearance, pane_accent=region_accent,
            pane_accents=pane_accents,
            typography=typography,
        )
    elif isinstance(draw, ScrollbarDraw):
        _paint_scrollbar(
            pygame_module, surface, region, region_rect, draw,
            appearance=appearance, pane_accent=region_accent,
        )
    elif isinstance(draw, DividerDraw):
        _paint_divider(
            pygame_module, surface, region, region_rect, draw,
            appearance=appearance, pane_accent=region_accent,
            pane_accents=pane_accents,
        )
    elif isinstance(draw, MeterDraw):
        _paint_meter(
            pygame_module,
            surface,
            font,
            region,
            region_rect,
            draw,
            appearance=appearance,
        )
    elif isinstance(draw, StatusDraw):
        _paint_status(
            pygame_module,
            surface,
            region,
            region_rect,
            draw,
            appearance=appearance,
        )
    elif isinstance(draw, PlotDraw):
        _paint_plot(
            pygame_module,
            surface,
            region,
            region_rect,
            draw,
            series_by_key[
                (region.owner_id, region.owner_generation, draw.series_id)
            ],
        )
    elif isinstance(draw, WaveformDraw):
        _paint_waveform(
            pygame_module,
            surface,
            region,
            region_rect,
            draw,
            series_by_key[
                (region.owner_id, region.owner_generation, draw.series_id)
            ],
        )
    elif isinstance(draw, MenuBarDraw):
        targets, popups = _paint_menu_bar(
            pygame_module,
            surface,
            control_font,
            region,
            region_rect,
            draw,
            cell_w,
            cell_h,
            hovered=hovered,
            pressed=pressed,
            appearance=appearance,
            pane_accent=region_accent,
            pane_header=(
                pane_accents.header_for_region(region)
                if pane_accents is not None else None
            ),
            typography=typography,
        )
        hit_entries.extend(targets)
        region_popups.extend(popups)
    elif isinstance(draw, TextAreaDraw):
        hit_entries.extend(
            _paint_text_area(
                pygame_module,
                surface,
                font,
                region,
                region_rect,
                draw,
                appearance=appearance,
                pane_accent=region_accent,
            )
        )
    elif isinstance(draw, TextGridDraw):
        hit_entries.extend(
            _paint_text_grid(
                pygame_module,
                surface,
                control_font,
                region,
                region_rect,
                draw,
                cell_w,
                appearance=appearance,
                pane_accent=region_accent,
                typography=typography,
            )
        )
    elif isinstance(draw, ItemViewDraw):
        hit_entries.extend(
            _paint_item_view(
                pygame_module,
                surface,
                font,
                region,
                region_rect,
                draw,
                control_font=control_font,
                appearance=appearance,
                pane_accent=region_accent,
                typography=typography,
            )
        )
    elif isinstance(draw, DocumentDraw):
        hit_entries.extend(
            _paint_document(
                pygame_module,
                surface,
                font,
                region,
                region_rect,
                draw,
                appearance=appearance,
                pane_accent=region_accent,
            )
        )
    elif isinstance(draw, FieldDraw):
        hit_entries.extend(_paint_field(
            pygame_module, surface, font, region, region_rect, draw,
            cell_w, cell_h, hovered=hovered, pressed=pressed, appearance=appearance,
            pane_accent=region_accent,
            typography=typography,
        ))
    elif isinstance(draw, DialogDraw):
        hit_entries.extend(_paint_dialog(
            pygame_module, surface, control_font, region, region_rect, draw,
            cell_w, cell_h, appearance=appearance, pane_accent=region_accent,
        ))
    elif isinstance(draw, ButtonDraw):
        hit_entries.extend(_paint_button(
            pygame_module, surface,
            typography.menu if typography is not None else control_font, region, region_rect, draw,
            cell_w, cell_h, hovered=hovered, pressed=pressed, appearance=appearance,
            pane_accent=region_accent,
        ))
    elif isinstance(draw, TaskBarDraw):
        hit_entries.extend(_paint_taskbar(
            pygame_module, surface, control_font, region, region_rect, draw,
            cell_w, cell_h, hovered=hovered, pressed=pressed, appearance=appearance,
            pane_accents=pane_accents,
            typography=typography,
        ))
    elif isinstance(draw, TabSetDraw):
        hit_entries.extend(
            _paint_tabset(
                pygame_module,
                surface,
                control_font,
                region,
                region_rect,
                draw,
                cell_w,
                cell_h,
                hovered=hovered,
                pressed=pressed,
                appearance=appearance,
                pane_accent=region_accent,
                typography=typography,
            )
        )
    else:  # Legitimate newer kinds remain fail-closed until implemented.
        raise TypeError("unsupported retained draw value")


def _region_rect(region, cell_width: int, cell_height: int) -> _WideRect:
    return _WideRect(
        region.logical_x * cell_width,
        region.logical_y * cell_height,
        region.logical_cols * cell_width,
        region.logical_rows * cell_height,
    )


def _region_occlusion(pygame_module, region, region_rect, viewport) -> tuple:
    coverage = _bounded_pygame_rect(pygame_module, region_rect, viewport)
    if coverage.width <= 0 or coverage.height <= 0:
        return ()
    return (
        RegionOcclusion(
            region.owner_id,
            region.owner_generation,
            region.region_id,
            PixelRect(coverage.left, coverage.top, coverage.right, coverage.bottom),
        ),
    )


def _meets(extent: PixelRect | None, area: PixelRect) -> bool:
    return (
        extent is not None
        and extent.left < area.right
        and area.left < extent.right
        and extent.top < area.bottom
        and area.top < extent.bottom
    )


def retained_plane_layout(
    pygame_module,
    plane: RetainedDrawPlane,
    width: int,
    height: int,
    cell_width: int,
    cell_height: int,
    *,
    control_font,
    appearance: Appearance = REFERENCE_APPEARANCE,
) -> tuple[PaintedRegion, ...]:
    """Lay PLANE out on a WIDTH by HEIGHT frame without painting it.

    Each region gets its full-frame viewport and occlusion entry, and each
    draw its identity and extent; no draw has hit entries yet.
    """

    if not isinstance(appearance, Appearance):
        raise TypeError("appearance must be Appearance")
    if not isinstance(plane, RetainedDrawPlane):
        raise TypeError("plane must be RetainedDrawPlane")
    cell_w = _integer("cell_width", cell_width, minimum=1)
    cell_h = _integer("cell_height", cell_height, minimum=1)
    frame = _FullSurfaceBounds(pygame_module, width, height)
    regions = []
    for region in plane.regions:
        region_rect = _region_rect(region, cell_w, cell_h)
        viewport = _region_viewport(pygame_module, frame, region, region_rect)
        regions.append(
            PaintedRegion(
                (region.owner_id, region.owner_generation, region.region_id),
                None
                if viewport.width <= 0 or viewport.height <= 0
                else _pixel_rect(viewport),
                _region_occlusion(pygame_module, region, region_rect, viewport),
                tuple(
                    PaintedDraw(
                        retained_draw_key(draw),
                        _draw_extent(
                            pygame_module,
                            region,
                            region_rect,
                            viewport,
                            draw,
                            cell_w,
                            cell_h,
                            control_font,
                        ),
                    )
                    for draw in region.draws
                ),
            )
        )
    return tuple(regions)


_INACTIVE_SCRIM = (8, 11, 16, 140)


def _inactive_entries(entries) -> tuple[HitMapEntry, ...]:
    """A control beneath an open modal region takes no input (RETAINED-1
    section 9): each of its targets becomes a surface over the same
    pixels, which swallows a point without starting a raw gesture."""

    result = []
    for entry in entries:
        identity = getattr(entry, "identity", None)
        if identity is None:
            result.append(entry)
            continue
        result.append(ControlSurface(
            identity.owner_id, identity.owner_generation, identity.control_id, entry.rect,
        ))
    return tuple(result)


def _dim(pygame_module, surface, extent: PixelRect | None) -> None:
    """Show the pixels of an inactive control as inactive, under the
    current clip."""

    if extent is None:
        return
    visible = pygame_module.Rect(
        extent.left, extent.top, extent.right - extent.left, extent.bottom - extent.top,
    ).clip(surface.get_clip())
    if visible.width <= 0 or visible.height <= 0:
        return
    layer = pygame_module.Surface(visible.size, flags=pygame_module.SRCALPHA)
    layer.fill(_INACTIVE_SCRIM)
    surface.blit(layer, visible.topleft)


def _paint_region(
    pygame_module,
    surface,
    font,
    control_font,
    region,
    planned: PaintedRegion,
    cell_w: int,
    cell_h: int,
    glyphs: dict,
    image_surfaces,
    series_by_key,
    hovered,
    pressed,
    area: PixelRect | None = None,
    *,
    appearance: Appearance = REFERENCE_APPEARANCE,
    pane_accents: PaneAccentMap | None = None,
    typography: LookTypography | None = None,
) -> list[list]:
    """Paint REGION's draws in order, then the popups they opened.

    With AREA, only the draws whose extent meets it are painted.  Returns
    ``[draw index, entries, popup entries]`` for each painted draw.
    """

    region_rect = _region_rect(region, cell_w, cell_h)
    if region.ground and planned.viewport is not None:
        vp = planned.viewport
        left = vp.left if area is None else max(vp.left, area.left)
        top = vp.top if area is None else max(vp.top, area.top)
        right = vp.right if area is None else min(vp.right, area.right)
        bottom = vp.bottom if area is None else min(vp.bottom, area.bottom)
        if left < right and top < bottom:
            ground_rect = pygame_module.Rect(left, top, right - left, bottom - top)
            surface.fill(
                appearance.surface
                if (appearance.flowing or appearance.is_console or appearance.is_print)
                else _COLLECTION_SURFACE,
                ground_rect,
            )
            if (
                not region.clipped
                and pane_accents is not None
                and pane_accents.taskbar_band is not None
            ):
                tb_row, tb_rows = pane_accents.taskbar_band
                tb_top = region_rect.top + tb_row * cell_h
                tb_h = tb_rows * cell_h
                if appearance.is_print:
                    rule_h = 2 if tb_h >= 10 else 1
                    rule = _clipped_python_rect(
                        pygame_module, vp.left, tb_top, vp.right, tb_top + rule_h, ground_rect
                    )
                    if rule is not None:
                        surface.fill(appearance.border, rule)
                elif appearance.is_console and pane_accents.taskbar_connector_cols is not None:
                    c_left, c_right = pane_accents.taskbar_connector_cols
                    x0 = region_rect.left + c_left * cell_w + 14
                    x1 = region_rect.left + c_right * cell_w - 14
                    if x1 > x0:
                        mid_y = tb_top + tb_h // 2
                        conn = _clipped_python_rect(
                            pygame_module, x0, mid_y - 1, x1, mid_y + 1, ground_rect
                        )
                        if conn is not None:
                            surface.fill(appearance.rule, conn)
    popups: list[_MenuPopup] = []
    owners: list[int] = []
    painted: list[list] = []
    for index, (draw, planned_draw) in enumerate(zip(region.draws, planned.draws)):
        if area is not None and not _meets(planned_draw.extent, area):
            continue
        entries: list[HitMapEntry] = []
        popups_start = len(popups)
        _paint_draw(
            pygame_module,
            surface,
            font,
            control_font,
            region,
            region_rect,
            draw,
            cell_w,
            cell_h,
            glyphs,
            image_surfaces,
            series_by_key,
            hovered,
            pressed,
            entries,
            popups,
            appearance=appearance,
            pane_accents=pane_accents,
            typography=typography,
        )
        owners.extend([len(painted)] * (len(popups) - popups_start))
        if region.inactive_controls and getattr(draw, "control_id", None) in (
                region.inactive_controls):
            _dim(pygame_module, surface, planned_draw.extent)
            entries = list(_inactive_entries(entries))
        painted.append([index, tuple(entries), []])
    # Zero-gap Print panes paint their crisp 2px right/bottom ink rules flush
    # along the pane viewport edge after pane content and before open popups.
    pane_header = (
        pane_accents.header_for_region(region)
        if (appearance.is_print and pane_accents is not None)
        else None
    )
    if (
        pane_header is not None
        and (pane_header.print_right_edge or pane_header.print_bottom_edge)
        and planned.viewport is not None
    ):
        vp = planned.viewport
        clip_left = vp.left if area is None else max(vp.left, area.left)
        clip_top = vp.top if area is None else max(vp.top, area.top)
        clip_right = vp.right if area is None else min(vp.right, area.right)
        clip_bottom = vp.bottom if area is None else min(vp.bottom, area.bottom)
        if clip_left < clip_right and clip_top < clip_bottom:
            edge_clip = pygame_module.Rect(
                clip_left, clip_top, clip_right - clip_left, clip_bottom - clip_top
            )
            prior_clip = surface.get_clip()
            try:
                surface.set_clip(edge_clip)
                paint_print_edge_borders(
                    pygame_module,
                    surface,
                    vp,
                    edge_clip,
                    appearance,
                    right_edge=pane_header.print_right_edge,
                    bottom_edge=pane_header.print_bottom_edge,
                    clipped_rect_fn=_clipped_python_rect,
                )
            finally:
                surface.set_clip(prior_clip)
    # A popup is a renderer-owned foreground surface above this region's
    # ordinary controls and objects.  Keep both its pixels and item targets
    # here so a later collection cannot cover the popup while its old hits
    # remain active.  Higher regions still paint and occlude afterward.
    region_accent = (
        pane_accents.for_region(region, appearance)
        if pane_accents is not None else appearance.pane_accent(0)
    )
    for popup, owner in zip(popups, owners):
        prior_clip = surface.get_clip()
        try:
            surface.set_clip(popup.viewport)
            popup_entries = painted[owner][2]
            popup_entries.extend(
                _paint_popup(
                    pygame_module,
                    surface,
                    control_font,
                    region,
                    popup.anchor,
                    popup.viewport,
                    popup.menu,
                    popup.title,
                    popup.metrics,
                    root_enabled=popup.root_enabled,
                    hovered=hovered,
                    pressed=pressed,
                    appearance=appearance,
                    pane_accent=region_accent,
                    typography=typography,
                    cell_height=cell_h,
                )
            )
        finally:
            surface.set_clip(prior_clip)
    if region.inactive_controls:
        for record in painted:
            draw = region.draws[record[0]]
            if getattr(draw, "control_id", None) in region.inactive_controls:
                record[2][:] = _inactive_entries(record[2])
    return painted


def composite_draw_plane_result(
    pygame_module,
    surface,
    plane,
    font,
    cell_width: int,
    cell_height: int,
    *,
    resource_surfaces: Mapping[ImageSurfaceKey, object] | None = None,
    control_font=None,
    hovered: ControlIdentity | None = None,
    pressed: ControlIdentity | None = None,
    appearance: Appearance = REFERENCE_APPEARANCE,
) -> CompositeDrawResult:
    """Paint one plane and return its deterministic semantic hit map.

    The caller retains the pygame surface.  All hit geometry is copied into
    immutable, renderer-owned integer values and therefore remains stable when
    pygame reuses or mutates Rect instances after this pass.
    """
    if not isinstance(appearance, Appearance):
        raise TypeError("appearance must be Appearance")
    if not isinstance(plane, RetainedDrawPlane):
        raise TypeError("plane must be RetainedDrawPlane")
    cell_w = _integer("cell_width", cell_width, minimum=1)
    cell_h = _integer("cell_height", cell_height, minimum=1)
    control_font = font if control_font is None else control_font
    hovered = _optional_identity("hovered", hovered)
    pressed = _optional_identity("pressed", pressed)
    image_surfaces = _preflight_image_surfaces(
        pygame_module,
        plane,
        resource_surfaces,
    )
    series_by_key = {history.key: history.samples for history in plane.series}
    pane_accents = build_pane_accents(plane, appearance)
    typography = resolve_look_typography(pygame_module, control_font, cell_h, appearance.look)
    layout = retained_plane_layout(
        pygame_module,
        plane,
        *surface.get_size(),
        cell_w,
        cell_h,
        control_font=control_font,
        appearance=appearance,
    )
    hit_entries: list[HitMapEntry] = []
    glyphs = {}
    painted_regions: list[PaintedRegion] = []
    for region, planned in zip(plane.regions, layout):
        region_rect = _region_rect(region, cell_w, cell_h)
        occlusion = _region_occlusion(
            pygame_module,
            region,
            region_rect,
            _region_viewport(pygame_module, surface, region, region_rect),
        )
        painted = _paint_region(
            pygame_module,
            surface,
            font,
            control_font,
            region,
            planned,
            cell_w,
            cell_h,
            glyphs,
            image_surfaces,
            series_by_key,
            hovered,
            pressed,
            appearance=appearance,
            pane_accents=pane_accents,
            typography=typography,
        )
        record = PaintedRegion(
            planned.key,
            planned.viewport,
            occlusion,
            tuple(
                replace(planned.draws[index], entries=entries,
                        popup_entries=tuple(popup_entries))
                for index, entries, popup_entries in painted
            ),
        )
        painted_regions.append(record)
        hit_entries.extend(record.entries())
    return CompositeDrawResult(surface, tuple(hit_entries), tuple(painted_regions))


def repaint_draw_plane_area(
    pygame_module,
    surface,
    plane,
    font,
    cell_width: int,
    cell_height: int,
    area: PixelRect,
    *,
    layout: tuple[PaintedRegion, ...],
    resource_surfaces: Mapping[ImageSurfaceKey, object] | None = None,
    control_font=None,
    hovered: ControlIdentity | None = None,
    pressed: ControlIdentity | None = None,
    appearance: Appearance = REFERENCE_APPEARANCE,
) -> dict[tuple, tuple[tuple[HitMapEntry, ...], tuple[HitMapEntry, ...]]]:
    """Repaint, under the clip AREA, every draw of PLANE whose extent meets it.

    LAYOUT is PLANE's ``retained_plane_layout`` for SURFACE.  The caller has
    already painted everything below the plane inside AREA.  Draws are
    painted in painter order, each region's popups after its draws, so inside
    AREA this gives the pixels a full composition gives.  Returns each
    painted draw's entries and popup entries by region and draw identity;
    only a draw whose whole extent lies in AREA painted its exact entries.
    """

    if not isinstance(appearance, Appearance):
        raise TypeError("appearance must be Appearance")
    if not isinstance(plane, RetainedDrawPlane):
        raise TypeError("plane must be RetainedDrawPlane")
    if not isinstance(area, PixelRect):
        raise TypeError("area must be PixelRect")
    cell_w = _integer("cell_width", cell_width, minimum=1)
    cell_h = _integer("cell_height", cell_height, minimum=1)
    control_font = font if control_font is None else control_font
    hovered = _optional_identity("hovered", hovered)
    pressed = _optional_identity("pressed", pressed)
    image_surfaces = _preflight_image_surfaces(pygame_module, plane, resource_surfaces)
    series_by_key = {history.key: history.samples for history in plane.series}
    pane_accents = build_pane_accents(plane, appearance)
    typography = resolve_look_typography(pygame_module, control_font, cell_h, appearance.look)
    glyphs = {}
    painted_draws = {}
    prior_clip = surface.get_clip()
    try:
        surface.set_clip(
            pygame_module.Rect(area.left, area.top, area.width, area.height)
        )
        for region, planned in zip(plane.regions, layout):
            if not _meets(planned.viewport, area):
                continue
            for index, entries, popup_entries in _paint_region(
                pygame_module,
                surface,
                font,
                control_font,
                region,
                planned,
                cell_w,
                cell_h,
                glyphs,
                image_surfaces,
                series_by_key,
                hovered,
                pressed,
                area,
                appearance=appearance,
                pane_accents=pane_accents,
                typography=typography,
            ):
                painted_draws[(planned.key, planned.draws[index].key)] = (
                    entries,
                    tuple(popup_entries),
                )
    finally:
        surface.set_clip(prior_clip)
    return painted_draws


def composite_draw_plane(
    pygame_module,
    surface,
    plane,
    font,
    cell_width: int,
    cell_height: int,
    *,
    resource_surfaces: Mapping[ImageSurfaceKey, object] | None = None,
    control_font=None,
    hovered: ControlIdentity | None = None,
    pressed: ControlIdentity | None = None,
    appearance: Appearance = REFERENCE_APPEARANCE,
):
    """Composite the draw plane between caller-owned CELL and cursor layers."""
    return composite_draw_plane_result(
        pygame_module,
        surface,
        plane,
        font,
        cell_width,
        cell_height,
        resource_surfaces=resource_surfaces,
        control_font=control_font,
        hovered=hovered,
        pressed=pressed,
        appearance=appearance,
    ).surface


__all__ = [
    "CompositeDrawResult",
    "PaintedDraw",
    "PaintedRegion",
    "ControlHitTarget",
    "FieldHitTarget",
    "ControlIdentity",
    "ControlSurface",
    "DialogHitTarget",
    "HitMapEntry",
    "ImageSurfaceKey",
    "PixelRect",
    "PointerTarget",
    "RegionOcclusion",
    "HIT_MAP_ENTRY_TYPES",
    "ItemHitTarget",
    "ItemPart",
    "ResidualPoint",
    "TextHitTarget",
    "TextPosition",
    "composite_draw_plane",
    "composite_draw_plane_result",
    "repaint_draw_plane_area",
    "retained_plane_layout",
    "hit_test_hit_map",
    "resolve_pointer",
    "opaque_cell_coverage",
    "unorm_high_edge",
    "unorm_low_edge",
]
