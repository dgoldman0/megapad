# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Renderer-facing generic draw projection of one immutable terminal composite.

The retained scene model deliberately remains richer than any one renderer
slice. This module is the fail-closed boundary for the first visible slice: it
copies only the active, physically visible root draw values needed by a view
sink and preserves their exact composite scope and deterministic draw order.
Hidden rebuild targets never cross this boundary.
"""

from __future__ import annotations

import operator
from collections.abc import Mapping
from dataclasses import dataclass

from .apt1 import UINT32_MAX, UINT64_MAX
from .cell_model import TerminalView
from .output_coordinator import CompositeTerminalView
from .retained_model import OwnerIdentity, ResourceFormat
from .retained_resources import RGBAResource
from .retained_scene import (
    CONTROL_ALLOWED_STATES,
    CONTROL_STATE_MASK,
    ChromeOrientation,
    GLYPH_RUN_ATTRIBUTE_MASK,
    ROOT_CONTROL_KINDS,
    ControlDefinition,
    ControlKind,
    ControlState,
    DividerBody,
    GroupBody,
    GlyphRunBody,
    ImageBody,
    ImageClip,
    ImageFit,
    MeterBody,
    ObjectBounds,
    ObjectDefinition,
    OwnerScene,
    PaneBody,
    Point,
    PlotBody,
    PolylineBody,
    ReadoutBody,
    RGBA,
    RegionDefinition,
    RetainedScene,
    Sample,
    SceneModelState,
    ScrollbarBody,
    SeriesDefinition,
    StatusBody,
    StatusFieldBody,
    StatusSeverity,
    WaveformBody,
    control_beneath_modal,
    validate_control_shape,
    validate_pane_shape,
    validate_status_field_shape,
)
from .semantic_content import SemanticTextContent
from .semantic_dialogs import ButtonContent, DialogContent
from .semantic_fields import FieldContent
from .semantic_items import ItemViewContent
from .semantic_documents import DocumentContent
from .update_authority import TerminalGeometry


INT32_MIN = -(1 << 31)
INT32_MAX = (1 << 31) - 1
INT64_MIN = -(1 << 63)
INT64_MAX = (1 << 63) - 1


class RetainedViewError(ValueError):
    """The immutable composite cannot be consumed by the draw-plane slice."""


def _integer(name: str, value, *, minimum: int, maximum: int) -> int:
    if isinstance(value, bool):
        raise TypeError(f"{name} must be an integer, not bool")
    try:
        result = operator.index(value)
    except TypeError as exc:
        raise TypeError(f"{name} must be an integer") from exc
    if not minimum <= result <= maximum:
        raise ValueError(f"{name} must be between {minimum} and {maximum}")
    return int(result)


def _boolean(name: str, value) -> bool:
    if not isinstance(value, bool):
        raise TypeError(f"{name} must be bool")
    return value


def _control_state(
    name: str,
    value,
    kind: ControlKind,
    *,
    visible_draw: bool,
) -> ControlState:
    if isinstance(value, bool):
        raise TypeError(f"{name} must not be bool")
    try:
        state_bits = operator.index(value)
    except TypeError as exc:
        raise TypeError(f"{name} must be ControlState-compatible") from exc
    if state_bits < 0 or state_bits > 0xFFFF:
        raise ValueError(f"{name} must fit u16")
    state = ControlState(state_bits)
    if int(state) & ~int(CONTROL_STATE_MASK):
        raise ValueError(f"{name} contains reserved CONTROL-1 bits")
    if int(state) & ~int(CONTROL_ALLOWED_STATES[kind]):
        raise ValueError(f"{name} contains bits not defined for {kind.name}")
    if state & (ControlState.OPEN | ControlState.SELECTED) and not (
        state & ControlState.VISIBLE and state & ControlState.ENABLED
    ):
        raise ValueError("open or selected controls must be visible and enabled")
    if kind is ControlKind.TASK and state & ControlState.SELECTED and state & ControlState.MINIMIZED:
        raise ValueError("TASK cannot be selected and minimized")
    if visible_draw and not state & ControlState.VISIBLE:
        raise ValueError(f"{kind.name} draw must be visible")
    return state


def _control_text(name: str, value, *, nonempty: bool) -> str:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be str")
    if nonempty and not value:
        raise ValueError(f"{name} must be nonempty")
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        raise ValueError(f"{name} contains a control character")
    try:
        value.encode("utf-8", "strict")
    except UnicodeEncodeError as exc:
        raise ValueError(f"{name} contains a non-scalar surrogate") from exc
    return value


@dataclass(frozen=True, slots=True)
class DisplayScope:
    """Exact immutable model scope carried to a physical view sink."""

    attachment_epoch: int
    session_id: int
    presentation_epoch: int
    model_revision: int
    geometry_generation: int
    cell_revision: int
    retained_revision: int | None

    def __post_init__(self) -> None:
        for name, minimum, maximum in (
            ("attachment_epoch", 1, UINT64_MAX),
            ("session_id", 1, UINT64_MAX),
            ("presentation_epoch", 0, UINT32_MAX),
            ("model_revision", 0, UINT64_MAX),
            ("geometry_generation", 0, UINT64_MAX),
            ("cell_revision", 0, UINT64_MAX),
        ):
            object.__setattr__(
                self,
                name,
                _integer(name, getattr(self, name), minimum=minimum, maximum=maximum),
            )
        retained_revision = self.retained_revision
        if retained_revision is not None:
            object.__setattr__(
                self,
                "retained_revision",
                _integer(
                    "retained_revision",
                    retained_revision,
                    minimum=0,
                    maximum=UINT64_MAX,
                ),
            )
        if self.cell_revision > self.model_revision:
            raise ValueError("CELL revision cannot exceed the composite revision")
        if (
            self.retained_revision is not None
            and self.retained_revision > self.model_revision
        ):
            raise ValueError("retained revision cannot exceed the composite revision")


@dataclass(frozen=True, slots=True)
class GlyphRunDraw:
    """One visible styled glyph run with an exact GROUP bounds path."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    foreground: RGBA
    background: RGBA
    attributes: int
    text: str
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        if not isinstance(self.foreground, RGBA) or not isinstance(
            self.background, RGBA
        ):
            raise TypeError("glyph-run colors must be RGBA")
        attributes = _integer(
            "attributes", self.attributes, minimum=0, maximum=0xFFFF
        )
        if attributes & ~GLYPH_RUN_ATTRIBUTE_MASK:
            raise ValueError("attributes contain unsupported GLYPH_RUN bits")
        object.__setattr__(self, "attributes", attributes)
        if not isinstance(self.text, str):
            raise TypeError("text must be str")
        if "\0" in self.text or "\r" in self.text or "\n" in self.text:
            raise ValueError("glyph-run text contains NUL, CR, or LF")
        try:
            self.text.encode("utf-8", "strict")
        except UnicodeEncodeError as exc:
            raise ValueError("glyph-run text contains a non-scalar surrogate") from exc
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


def _object_bounds_path(name: str, value) -> tuple[ObjectBounds, ...]:
    bounds = tuple(value)
    if any(not isinstance(item, ObjectBounds) for item in bounds):
        raise TypeError(f"{name} must contain only ObjectBounds values")
    return tuple(
        ObjectBounds(
            item.cell_x,
            item.cell_y,
            item.cell_cols,
            item.cell_rows,
        )
        for item in bounds
    )


@dataclass(frozen=True, slots=True)
class PolylineDraw:
    """One visible straight-segment path with renderer-owned rasterization."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    points: tuple[Point, ...]
    stroke_width: int
    color: RGBA
    closed: bool
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        object.__setattr__(
            self,
            "bounds",
            ObjectBounds(
                self.bounds.cell_x,
                self.bounds.cell_y,
                self.bounds.cell_cols,
                self.bounds.cell_rows,
            ),
        )
        points = tuple(self.points)
        if len(points) < 2 or any(not isinstance(point, Point) for point in points):
            raise ValueError("polyline draw requires at least two Point values")
        object.__setattr__(
            self,
            "points",
            tuple(Point(point.x, point.y) for point in points),
        )
        object.__setattr__(
            self,
            "stroke_width",
            _integer(
                "stroke_width",
                self.stroke_width,
                minimum=1,
                maximum=UINT32_MAX,
            ),
        )
        if not isinstance(self.color, RGBA):
            raise TypeError("color must be RGBA")
        if not isinstance(self.closed, bool):
            raise TypeError("closed must be bool")
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class ImageDraw:
    """One visible renderer-neutral IMAGE reference and fit operation."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    resource_id: int
    fit: ImageFit
    opacity: int
    backdrop: bool = False
    parent_bounds: tuple[ObjectBounds, ...] = ()
    clip: ImageClip | None = None

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        object.__setattr__(
            self,
            "resource_id",
            _integer(
                "resource_id",
                self.resource_id,
                minimum=1,
                maximum=UINT64_MAX,
            ),
        )
        if isinstance(self.fit, bool):
            raise TypeError("fit must not be bool")
        try:
            fit = ImageFit(self.fit)
        except (TypeError, ValueError) as exc:
            raise ValueError("fit is not a RETAINED-1 IMAGE fit") from exc
        object.__setattr__(self, "fit", fit)
        object.__setattr__(
            self,
            "opacity",
            _integer("opacity", self.opacity, minimum=0, maximum=0xFF),
        )
        object.__setattr__(self, "backdrop", _boolean("backdrop", self.backdrop))
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )
        if self.clip is not None:
            if not isinstance(self.clip, ImageClip):
                raise TypeError("clip must be ImageClip or None")
            if (
                self.clip.x + self.clip.cols > self.bounds.cell_cols
                or self.clip.y + self.clip.rows > self.bounds.cell_rows
            ):
                raise ValueError("an IMAGE clip lies outside the object's rectangle")


@dataclass(frozen=True, slots=True)
class PaneDraw:
    """Root pane chrome with an explicit, independently clipped content region."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    content_region_id: int
    content_bounds: ObjectBounds
    title: str
    focused: bool = False
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self, "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        parent_bounds = _object_bounds_path("parent_bounds", self.parent_bounds)
        if parent_bounds:
            raise ValueError("PANE draw must be a root object")
        body = PaneBody(
            self.content_region_id, self.content_bounds, self.title, self.focused
        )
        # The containing draw region checks the distinct-region relationship.
        validate_pane_shape(
            body, bounds=self.bounds, region_id=0, parent_object_id=0, visible=True
        )
        object.__setattr__(self, "content_region_id", body.content_region_id)
        object.__setattr__(self, "focused", body.focused)
        object.__setattr__(self, "parent_bounds", parent_bounds)


@dataclass(frozen=True, slots=True)
class StatusFieldDraw:
    """One read-only status field with guest-assigned label and value slots."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    label: str
    value: str
    label_cols: int
    severity: StatusSeverity = StatusSeverity.NEUTRAL
    emphasized: bool = False
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self, "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        body = StatusFieldBody(
            self.label, self.value, self.label_cols, self.severity, self.emphasized
        )
        validate_status_field_shape(body, bounds=self.bounds)
        object.__setattr__(self, "label_cols", body.label_cols)
        object.__setattr__(self, "severity", body.severity)
        object.__setattr__(self, "emphasized", body.emphasized)
        object.__setattr__(
            self, "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class ScrollbarDraw:
    """One read-only proportional scrollbar chrome object."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    orientation: ChromeOrientation = ChromeOrientation.VERTICAL
    total: int = 0
    offset: int = 0
    visible: int = 0
    focused: bool = False
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self, "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        body = ScrollbarBody(
            self.orientation, self.total, self.offset, self.visible, self.focused,
        )
        object.__setattr__(self, "orientation", body.orientation)
        object.__setattr__(self, "total", body.total)
        object.__setattr__(self, "offset", body.offset)
        object.__setattr__(self, "visible", body.visible)
        object.__setattr__(self, "focused", body.focused)
        object.__setattr__(
            self, "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class DividerDraw:
    """One read-only structural divider chrome object."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    orientation: ChromeOrientation = ChromeOrientation.VERTICAL
    emphasized: bool = False
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self, "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        body = DividerBody(self.orientation, self.emphasized)
        object.__setattr__(self, "orientation", body.orientation)
        object.__setattr__(self, "emphasized", body.emphasized)
        object.__setattr__(
            self, "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class ImageResourceManifest:
    """Immutable IMAGE metadata; pixel bytes remain in the exact pinned resource.

    A resource always holds RGBA8 pixels, whatever format its upload used,
    and is known by its owner, generation and ID alone.
    """

    owner_id: int
    owner_generation: int
    resource_id: int
    format: ResourceFormat
    width: int
    height: int
    byte_length: int

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "resource_id"):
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
        if isinstance(self.format, bool):
            raise TypeError("format must not be bool")
        try:
            resource_format = ResourceFormat(self.format)
        except (TypeError, ValueError) as exc:
            raise ValueError("format is not a retained resource format") from exc
        object.__setattr__(self, "format", resource_format)
        for name in ("width", "height"):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=1,
                    maximum=UINT32_MAX,
                ),
            )
        object.__setattr__(
            self,
            "byte_length",
            _integer(
                "byte_length",
                self.byte_length,
                minimum=1,
                maximum=UINT64_MAX,
            ),
        )
        if resource_format is not ResourceFormat.RGBA8:
            raise ValueError("an IMAGE resource holds RGBA8 pixels")
        if self.byte_length != self.width * self.height * 4:
            raise ValueError("IMAGE resource length is not width * height * 4")

    @property
    def resource_key(self) -> tuple[int, int, int]:
        return self.owner_id, self.owner_generation, self.resource_id

    @property
    def key(
        self,
    ) -> tuple[int, int, int, ResourceFormat, int, int, int]:
        return (
            self.owner_id,
            self.owner_generation,
            self.resource_id,
            self.format,
            self.width,
            self.height,
            self.byte_length,
        )


@dataclass(frozen=True, slots=True)
class ReadoutDraw:
    """One canonical formatted instrument value."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    foreground: RGBA
    background: RGBA
    text: str
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        if not isinstance(self.foreground, RGBA) or not isinstance(self.background, RGBA):
            raise TypeError("readout colors must be RGBA")
        if not isinstance(self.text, str):
            raise TypeError("readout text must be str")
        if (
            not self.text
            or "\0" in self.text
            or "\r" in self.text
            or "\n" in self.text
        ):
            raise ValueError(
                "readout text must be nonempty and contain no NUL, CR, or LF"
            )
        try:
            self.text.encode("utf-8", "strict")
        except UnicodeEncodeError as exc:
            raise ValueError("readout text contains a non-scalar surrogate") from exc
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class MeterDraw:
    """One bounded scalar meter with renderer-owned orientation and label."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    foreground: RGBA
    background: RGBA
    vertical: bool
    show_value: bool
    minimum: int
    maximum: int
    value: int
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        if not isinstance(self.foreground, RGBA) or not isinstance(
            self.background, RGBA
        ):
            raise TypeError("meter colors must be RGBA")
        object.__setattr__(self, "vertical", _boolean("vertical", self.vertical))
        object.__setattr__(
            self,
            "show_value",
            _boolean("show_value", self.show_value),
        )
        for name in ("minimum", "maximum", "value"):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=INT64_MIN,
                    maximum=INT64_MAX,
                ),
            )
        if (
            self.minimum >= self.maximum
            or not self.minimum <= self.value <= self.maximum
        ):
            raise ValueError("meter range/value is invalid")
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class StatusDraw:
    """One binary numeric indicator with a renderer-neutral shape."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    inactive: RGBA
    active: RGBA
    value: int
    shape: int
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "object_id",
            _integer("object_id", self.object_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        if not isinstance(self.inactive, RGBA) or not isinstance(self.active, RGBA):
            raise TypeError("status colors must be RGBA")
        object.__setattr__(
            self,
            "value",
            _integer("value", self.value, minimum=INT64_MIN, maximum=INT64_MAX),
        )
        object.__setattr__(
            self,
            "shape",
            _integer("shape", self.shape, minimum=0, maximum=2),
        )
        object.__setattr__(
            self,
            "parent_bounds",
            _object_bounds_path("parent_bounds", self.parent_bounds),
        )


@dataclass(frozen=True, slots=True)
class SeriesHistoryDraw:
    """One immutable committed history shared by visible consumers."""

    owner_id: int
    owner_generation: int
    series_id: int
    samples: tuple[Sample, ...]

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "series_id"):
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
        samples = tuple(self.samples)
        if any(not isinstance(sample, Sample) for sample in samples):
            raise TypeError("series history must contain only Sample values")
        if any(
            current.timestamp_us >= following.timestamp_us
            for current, following in zip(samples, samples[1:])
        ):
            raise ValueError("series history timestamps are not strictly increasing")
        object.__setattr__(
            self,
            "samples",
            samples,
        )

    @property
    def key(self) -> tuple[int, int, int]:
        return self.owner_id, self.owner_generation, self.series_id


@dataclass(frozen=True, slots=True)
class PlotDraw:
    """One plot referencing a separately copied committed history."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    series_id: int
    minimum: int
    maximum: int
    line: RGBA
    fill: RGBA
    fill_to_minimum: bool
    draw_points: bool
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        _validate_series_draw(self, include_zero_line=False)
        object.__setattr__(
            self,
            "fill_to_minimum",
            _boolean("fill_to_minimum", self.fill_to_minimum),
        )
        object.__setattr__(
            self,
            "draw_points",
            _boolean("draw_points", self.draw_points),
        )


@dataclass(frozen=True, slots=True)
class WaveformDraw:
    """One waveform referencing a separately copied committed history."""

    object_id: int
    z_order: int
    bounds: ObjectBounds
    series_id: int
    minimum: int
    maximum: int
    trace: RGBA
    zero_line: RGBA
    zero_value: int
    draw_zero_line: bool
    parent_bounds: tuple[ObjectBounds, ...] = ()

    def __post_init__(self) -> None:
        _validate_series_draw(self, include_zero_line=True)
        object.__setattr__(
            self,
            "draw_zero_line",
            _boolean("draw_zero_line", self.draw_zero_line),
        )


def _validate_series_draw(draw, *, include_zero_line: bool) -> None:
    object.__setattr__(
        draw,
        "object_id",
        _integer("object_id", draw.object_id, minimum=1, maximum=UINT64_MAX),
    )
    object.__setattr__(
        draw,
        "z_order",
        _integer("z_order", draw.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
    )
    if not isinstance(draw.bounds, ObjectBounds):
        raise TypeError("bounds must be ObjectBounds")
    object.__setattr__(
        draw,
        "series_id",
        _integer("series_id", draw.series_id, minimum=1, maximum=UINT64_MAX),
    )
    for name in ("minimum", "maximum"):
        object.__setattr__(
            draw,
            name,
            _integer(
                name,
                getattr(draw, name),
                minimum=INT64_MIN,
                maximum=INT64_MAX,
            ),
        )
    if draw.minimum >= draw.maximum:
        raise ValueError("series consumer minimum must be less than maximum")
    colors = (
        (draw.trace, draw.zero_line)
        if include_zero_line
        else (draw.line, draw.fill)
    )
    if any(not isinstance(color, RGBA) for color in colors):
        raise TypeError("series consumer colors must be RGBA")
    if include_zero_line:
        object.__setattr__(
            draw,
            "zero_value",
            _integer(
                "zero_value",
                draw.zero_value,
                minimum=INT64_MIN,
                maximum=INT64_MAX,
            ),
        )
        if not draw.minimum <= draw.zero_value <= draw.maximum:
            raise ValueError("waveform zero line is outside its range")
    object.__setattr__(
        draw,
        "parent_bounds",
        _object_bounds_path("parent_bounds", draw.parent_bounds),
    )


@dataclass(frozen=True, slots=True)
class MenuItemDraw:
    """One visible semantic menu item with renderer-owned geometry."""

    control_id: int
    state: ControlState
    order: int
    label: str
    shortcut: str

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "control_id",
            _integer("control_id", self.control_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "state",
            _control_state(
                "state",
                self.state,
                ControlKind.MENU_ITEM,
                visible_draw=True,
            ),
        )
        object.__setattr__(
            self,
            "order",
            _integer("order", self.order, minimum=0, maximum=UINT32_MAX),
        )
        object.__setattr__(
            self,
            "label",
            _control_text("label", self.label, nonempty=True),
        )
        object.__setattr__(
            self,
            "shortcut",
            _control_text("shortcut", self.shortcut, nonempty=False),
        )


@dataclass(frozen=True, slots=True)
class MenuSeparatorDraw:
    """One visible semantic separator with renderer-owned geometry."""

    control_id: int
    state: ControlState
    order: int

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "control_id",
            _integer("control_id", self.control_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "state",
            _control_state(
                "state",
                self.state,
                ControlKind.MENU_SEPARATOR,
                visible_draw=True,
            ),
        )
        object.__setattr__(
            self,
            "order",
            _integer("order", self.order, minimum=0, maximum=UINT32_MAX),
        )


MenuEntryDraw = MenuItemDraw | MenuSeparatorDraw


def _semantic_order_key(
    draw: MenuEntryDraw | MenuDraw | TabDraw | TaskDraw,
) -> tuple[int, int]:
    return draw.order, draw.control_id


@dataclass(frozen=True, slots=True)
class MenuDraw:
    """One visible menu; entries exist only while it is authoritatively open."""

    control_id: int
    state: ControlState
    order: int
    label: str
    entries: tuple[MenuEntryDraw, ...]

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "control_id",
            _integer("control_id", self.control_id, minimum=1, maximum=UINT64_MAX),
        )
        state = _control_state(
            "state",
            self.state,
            ControlKind.MENU,
            visible_draw=True,
        )
        object.__setattr__(self, "state", state)
        object.__setattr__(
            self,
            "order",
            _integer("order", self.order, minimum=0, maximum=UINT32_MAX),
        )
        object.__setattr__(
            self,
            "label",
            _control_text("label", self.label, nonempty=True),
        )
        entries = tuple(self.entries)
        if any(not isinstance(entry, (MenuItemDraw, MenuSeparatorDraw)) for entry in entries):
            raise TypeError("entries must contain only semantic menu-entry draws")
        if not state & ControlState.OPEN and entries:
            raise ValueError("a closed menu cannot contain visible entries")
        if len({entry.order for entry in entries}) != len(entries):
            raise ValueError("menu entry order is duplicated")
        if tuple(sorted(entries, key=_semantic_order_key)) != entries:
            raise ValueError("menu entries are not in semantic order")
        if (
            sum(
                isinstance(entry, MenuItemDraw)
                and bool(entry.state & ControlState.SELECTED)
                for entry in entries
            )
            > 1
        ):
            raise ValueError("MENU has multiple selected items")
        object.__setattr__(self, "entries", entries)


@dataclass(frozen=True, slots=True)
class MenuBarDraw:
    """One visible semantic menu root anchored in CELL_RECT32 geometry."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    menus: tuple[MenuDraw, ...]

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "control_id",
            _integer("control_id", self.control_id, minimum=1, maximum=UINT64_MAX),
        )
        object.__setattr__(
            self,
            "state",
            _control_state(
                "state",
                self.state,
                ControlKind.MENU_BAR,
                visible_draw=True,
            ),
        )
        order = _integer("order", self.order, minimum=0, maximum=UINT32_MAX)
        if order != 0:
            raise ValueError("MENU_BAR draw order must be zero")
        object.__setattr__(self, "order", order)
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("bounds must be ObjectBounds")
        menus = tuple(self.menus)
        if any(not isinstance(menu, MenuDraw) for menu in menus):
            raise TypeError("menus must contain only MenuDraw values")
        if len({menu.order for menu in menus}) != len(menus):
            raise ValueError("menu order is duplicated")
        if tuple(sorted(menus, key=_semantic_order_key)) != menus:
            raise ValueError("menus are not in semantic order")
        if sum(bool(menu.state & ControlState.OPEN) for menu in menus) > 1:
            raise ValueError("MENU_BAR has multiple open menus")
        if sum(bool(menu.state & ControlState.SELECTED) for menu in menus) > 1:
            raise ValueError("MENU_BAR has multiple selected menus")
        control_ids = {self.control_id}
        for menu in menus:
            descendants = (menu.control_id,) + tuple(
                entry.control_id for entry in menu.entries
            )
            descendant_ids = set(descendants)
            if (
                len(descendant_ids) != len(descendants)
                or control_ids & descendant_ids
            ):
                raise ValueError("MENU_BAR control IDs are duplicated")
            control_ids.update(descendant_ids)
        object.__setattr__(self, "menus", menus)


def _root_draw_fields(
    kind: ControlKind,
    control_id,
    state,
    order,
    z_order,
    bounds,
    content: (SemanticTextContent | ItemViewContent | FieldContent | DocumentContent
              | DialogContent | ButtonContent | None),
) -> tuple[
    int, ControlState, int, int, ObjectBounds,
    SemanticTextContent | ItemViewContent | FieldContent | DocumentContent
    | DialogContent | ButtonContent | None
]:
    control_id = _integer(
        "control_id", control_id, minimum=1, maximum=UINT64_MAX
    )
    state = _control_state("state", state, kind, visible_draw=True)
    order = _integer("order", order, minimum=0, maximum=UINT32_MAX)
    z_order = _integer(
        "z_order", z_order, minimum=INT32_MIN, maximum=INT32_MAX
    )
    if not isinstance(bounds, ObjectBounds):
        raise TypeError("bounds must be ObjectBounds")
    bounds = ObjectBounds(
        bounds.cell_x,
        bounds.cell_y,
        bounds.cell_cols,
        bounds.cell_rows,
    )
    if order:
        raise ValueError(f"{kind.name} draw order must be zero")
    if kind in (ControlKind.TEXT_AREA, ControlKind.TEXT_GRID):
        if not isinstance(content, SemanticTextContent):
            raise TypeError(f"{kind.name} draw requires SemanticTextContent")
    elif kind is ControlKind.ITEM_VIEW:
        if not isinstance(content, ItemViewContent):
            raise TypeError("ITEM_VIEW draw requires ItemViewContent")
    elif kind is ControlKind.FIELD:
        if not isinstance(content, FieldContent):
            raise TypeError("FIELD draw requires FieldContent")
    elif kind is ControlKind.DOCUMENT:
        if not isinstance(content, DocumentContent):
            raise TypeError("DOCUMENT draw requires DocumentContent")
    elif kind is ControlKind.DIALOG:
        if not isinstance(content, DialogContent):
            raise TypeError("DIALOG draw requires DialogContent")
    elif kind is ControlKind.BUTTON:
        if not isinstance(content, ButtonContent):
            raise TypeError("BUTTON draw requires ButtonContent")
    elif content is not None:
        raise ValueError(f"{kind.name} draw carries no semantic text content")
    return control_id, state, order, z_order, bounds, content


@dataclass(frozen=True, slots=True)
class TextAreaDraw:
    """One visible logical text area anchored in region-relative geometry."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    content: SemanticTextContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.TEXT_AREA,
            self.control_id,
            self.state,
            self.order,
            self.z_order,
            self.bounds,
            self.content,
        )
        assert content is not None
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "z_order", z_order)
        object.__setattr__(self, "bounds", bounds)
        object.__setattr__(self, "content", content)


@dataclass(frozen=True, slots=True)
class TextGridDraw:
    """One visible logical text grid anchored in region-relative geometry."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    content: SemanticTextContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.TEXT_GRID,
            self.control_id,
            self.state,
            self.order,
            self.z_order,
            self.bounds,
            self.content,
        )
        assert content is not None
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "z_order", z_order)
        object.__setattr__(self, "bounds", bounds)
        object.__setattr__(self, "content", content)


@dataclass(frozen=True, slots=True)
class ItemViewDraw:
    """One visible item view anchored in region-relative geometry."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    content: ItemViewContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.ITEM_VIEW,
            self.control_id,
            self.state,
            self.order,
            self.z_order,
            self.bounds,
            self.content,
        )
        assert content is not None
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "z_order", z_order)
        object.__setattr__(self, "bounds", bounds)
        object.__setattr__(self, "content", content)


@dataclass(frozen=True, slots=True)
class DocumentDraw:
    """One visible document anchored in region-relative geometry."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    content: DocumentContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.DOCUMENT,
            self.control_id,
            self.state,
            self.order,
            self.z_order,
            self.bounds,
            self.content,
        )
        assert content is not None
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "z_order", z_order)
        object.__setattr__(self, "bounds", bounds)
        object.__setattr__(self, "content", content)


@dataclass(frozen=True, slots=True)
class FieldDraw:
    """A typed field with immutable guest state and exact label/value slots."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    label: str
    content: FieldContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.FIELD, self.control_id, self.state, self.order,
            self.z_order, self.bounds, self.content,
        )
        assert isinstance(content, FieldContent)
        label = _control_text("label", self.label, nonempty=False)
        validate_control_shape(
            kind=ControlKind.FIELD, state=state, z_order=z_order,
            parent_control_id=0, order=order, bounds=bounds,
            label=label, shortcut="", content=content,
        )
        for name, value in (
            ("control_id", control_id), ("state", state), ("order", order),
            ("z_order", z_order), ("bounds", bounds), ("label", label),
            ("content", content),
        ):
            object.__setattr__(self, name, value)


@dataclass(frozen=True, slots=True)
class DialogDraw:
    """A dialog or notice: its title, its client-broken message lines and
    severity in exact slots; its contents are other roots above it."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    title: str
    content: DialogContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.DIALOG, self.control_id, self.state, self.order,
            self.z_order, self.bounds, self.content,
        )
        assert isinstance(content, DialogContent)
        title = _control_text("title", self.title, nonempty=False)
        validate_control_shape(
            kind=ControlKind.DIALOG, state=state, z_order=z_order,
            parent_control_id=0, order=order, bounds=bounds,
            label=title, shortcut="", content=content,
        )
        for name, value in (
            ("control_id", control_id), ("state", state), ("order", order),
            ("z_order", z_order), ("bounds", bounds), ("title", title),
            ("content", content),
        ):
            object.__setattr__(self, name, value)


@dataclass(frozen=True, slots=True)
class ButtonDraw:
    """A button: its label, optional shortcut, and role flags."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    label: str
    shortcut: str
    content: ButtonContent

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.BUTTON, self.control_id, self.state, self.order,
            self.z_order, self.bounds, self.content,
        )
        assert isinstance(content, ButtonContent)
        label = _control_text("label", self.label, nonempty=True)
        shortcut = _control_text("shortcut", self.shortcut, nonempty=False)
        validate_control_shape(
            kind=ControlKind.BUTTON, state=state, z_order=z_order,
            parent_control_id=0, order=order, bounds=bounds,
            label=label, shortcut=shortcut, content=content,
        )
        for name, value in (
            ("control_id", control_id), ("state", state), ("order", order),
            ("z_order", z_order), ("bounds", bounds), ("label", label),
            ("shortcut", shortcut), ("content", content),
        ):
            object.__setattr__(self, name, value)


@dataclass(frozen=True, slots=True)
class TabDraw:
    """One visible semantic tab with renderer-owned child geometry."""

    control_id: int
    state: ControlState
    order: int
    label: str
    shortcut: str

    def __post_init__(self) -> None:
        control_id = _integer(
            "control_id", self.control_id, minimum=1, maximum=UINT64_MAX
        )
        state = _control_state(
            "state", self.state, ControlKind.TAB, visible_draw=True
        )
        order = _integer("order", self.order, minimum=0, maximum=UINT32_MAX)
        label = _control_text("label", self.label, nonempty=True)
        shortcut = _control_text("shortcut", self.shortcut, nonempty=False)
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "label", label)
        object.__setattr__(self, "shortcut", shortcut)


@dataclass(frozen=True, slots=True)
class TabSetDraw:
    """One visible tabset root and its visible tabs in semantic order."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    tabs: tuple[TabDraw, ...]

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.TABSET,
            self.control_id,
            self.state,
            self.order,
            self.z_order,
            self.bounds,
            None,
        )
        assert content is None
        object.__setattr__(self, "control_id", control_id)
        object.__setattr__(self, "state", state)
        object.__setattr__(self, "order", order)
        object.__setattr__(self, "z_order", z_order)
        object.__setattr__(self, "bounds", bounds)
        tabs = tuple(self.tabs)
        if any(not isinstance(tab, TabDraw) for tab in tabs):
            raise TypeError("tabs must contain only TabDraw values")
        if len({tab.order for tab in tabs}) != len(tabs):
            raise ValueError("tab order is duplicated")
        if tuple(sorted(tabs, key=_semantic_order_key)) != tabs:
            raise ValueError("tabs are not in semantic order")
        if sum(bool(tab.state & ControlState.SELECTED) for tab in tabs) > 1:
            raise ValueError("TABSET has multiple selected tabs")
        tab_ids = tuple(tab.control_id for tab in tabs)
        if len(set(tab_ids)) != len(tab_ids) or self.control_id in tab_ids:
            raise ValueError("TABSET control IDs are duplicated")
        object.__setattr__(self, "tabs", tabs)


@dataclass(frozen=True, slots=True)
class TaskDraw:
    """One visible task or launcher with exact TASKBAR-relative geometry."""

    control_id: int
    kind: ControlKind
    state: ControlState
    order: int
    bounds: ObjectBounds
    label: str
    shortcut: str = ""

    def __post_init__(self) -> None:
        control_id = _integer("control_id", self.control_id, minimum=1, maximum=UINT64_MAX)
        if isinstance(self.kind, bool):
            raise TypeError("task kind must not be bool")
        try:
            kind = ControlKind(self.kind)
        except (TypeError, ValueError) as exc:
            raise ValueError("task kind is not a CONTROL-1 kind") from exc
        if kind not in (ControlKind.TASK, ControlKind.LAUNCHER):
            raise ValueError("task kind must be TASK or LAUNCHER")
        state = _control_state("state", self.state, kind, visible_draw=True)
        order = _integer("order", self.order, minimum=0, maximum=UINT32_MAX)
        if not isinstance(self.bounds, ObjectBounds):
            raise TypeError("task bounds must be ObjectBounds")
        bounds = ObjectBounds(
            self.bounds.cell_x, self.bounds.cell_y,
            self.bounds.cell_cols, self.bounds.cell_rows,
        )
        label = _control_text("label", self.label, nonempty=True)
        shortcut = _control_text("shortcut", self.shortcut, nonempty=False)
        validate_control_shape(
            kind=kind, state=state, z_order=0, parent_control_id=1,
            order=order, bounds=bounds, label=label, shortcut=shortcut, content=None,
        )
        for name, value in (
            ("control_id", control_id), ("kind", kind), ("state", state),
            ("order", order), ("bounds", bounds), ("label", label), ("shortcut", shortcut),
        ):
            object.__setattr__(self, name, value)


def _validate_task_bounds(root_bounds: ObjectBounds, bounds) -> None:
    """Check all authored slots, including slots of hidden scene children."""

    intervals = []
    for child in bounds:
        if (
            not 1 <= child.cell_rows <= root_bounds.cell_rows
            or child.cell_y != 0
            or child.cell_x < 0
        ):
            raise ValueError("TASKBAR children require nonnegative bounds within root height")
        right = child.cell_x + child.cell_cols
        if right > root_bounds.cell_cols:
            raise ValueError("TASKBAR child bounds exceed root bounds")
        intervals.append((child.cell_x, right))
    intervals.sort()
    if any(left[1] > right[0] for left, right in zip(intervals, intervals[1:])):
        raise ValueError("TASKBAR child bounds overlap")


@dataclass(frozen=True, slots=True)
class TaskBarDraw:
    """One visible taskbar whose tasks retain guest-assigned cell slots."""

    control_id: int
    state: ControlState
    order: int
    z_order: int
    bounds: ObjectBounds
    tasks: tuple[TaskDraw, ...]

    def __post_init__(self) -> None:
        control_id, state, order, z_order, bounds, content = _root_draw_fields(
            ControlKind.TASKBAR, self.control_id, self.state, self.order,
            self.z_order, self.bounds, None,
        )
        assert content is None
        validate_control_shape(
            kind=ControlKind.TASKBAR, state=state, z_order=z_order,
            parent_control_id=0, order=order, bounds=bounds,
            label="", shortcut="", content=None,
        )
        for name, value in (
            ("control_id", control_id), ("state", state), ("order", order),
            ("z_order", z_order), ("bounds", bounds),
        ):
            object.__setattr__(self, name, value)
        tasks = tuple(self.tasks)
        if any(not isinstance(task, TaskDraw) for task in tasks):
            raise TypeError("tasks must contain only TaskDraw values")
        if len({task.order for task in tasks}) != len(tasks):
            raise ValueError("task order is duplicated")
        if tuple(sorted(tasks, key=_semantic_order_key)) != tasks:
            raise ValueError("tasks are not in semantic order")
        if sum(bool(task.state & ControlState.SELECTED) for task in tasks) > 1:
            raise ValueError("TASKBAR has multiple selected tasks")
        task_ids = tuple(task.control_id for task in tasks)
        if len(set(task_ids)) != len(task_ids) or self.control_id in task_ids:
            raise ValueError("TASKBAR control IDs are duplicated")
        _validate_task_bounds(bounds, (task.bounds for task in tasks))
        object.__setattr__(self, "tasks", tasks)


ObjectDraw = (
    GlyphRunDraw
    | PolylineDraw
    | ImageDraw
    | PaneDraw
    | StatusFieldDraw
    | ScrollbarDraw
    | DividerDraw
    | ReadoutDraw
    | MeterDraw
    | StatusDraw
    | PlotDraw
    | WaveformDraw
)
SemanticRootDraw = (
    MenuBarDraw | TextAreaDraw | TextGridDraw | TabSetDraw
    | ItemViewDraw | TaskBarDraw | FieldDraw | DocumentDraw
    | DialogDraw | ButtonDraw
)
RetainedDraw = ObjectDraw | SemanticRootDraw

_OBJECT_DRAW_TYPES = (
    GlyphRunDraw,
    PolylineDraw,
    ImageDraw,
    PaneDraw,
    StatusFieldDraw,
    ScrollbarDraw,
    DividerDraw,
    ReadoutDraw,
    MeterDraw,
    StatusDraw,
    PlotDraw,
    WaveformDraw,
)


def _semantic_draw_control_ids(draw: SemanticRootDraw) -> set[int]:
    control_ids = {draw.control_id}
    if isinstance(draw, MenuBarDraw):
        for menu in draw.menus:
            control_ids.add(menu.control_id)
            control_ids.update(entry.control_id for entry in menu.entries)
    elif isinstance(draw, TabSetDraw):
        control_ids.update(tab.control_id for tab in draw.tabs)
    elif isinstance(draw, TaskBarDraw):
        control_ids.update(task.control_id for task in draw.tasks)
    return control_ids


def _draw_order_key(draw: RetainedDraw) -> tuple[int, int, int]:
    if isinstance(draw, _OBJECT_DRAW_TYPES):
        return draw.z_order, 0, draw.object_id
    return draw.z_order, 1, draw.control_id


def retained_draw_key(draw: RetainedDraw) -> tuple[str, int]:
    """The identity a draw keeps from one plane to the next in its region."""

    if isinstance(draw, _OBJECT_DRAW_TYPES):
        return "object", draw.object_id
    return "control", draw.control_id


def retained_draw_control_ids(draw: RetainedDraw) -> frozenset[int]:
    """The control IDs a draw carries: none for an object, else its own and
    those of its menus, menu entries or tabs."""

    if isinstance(draw, _OBJECT_DRAW_TYPES):
        return frozenset()
    return frozenset(_semantic_draw_control_ids(draw))


def retained_draw_order(draws) -> tuple[RetainedDraw, ...]:
    """Draws in the back-to-front order a region requires."""

    return tuple(sorted(draws, key=_draw_order_key))


@dataclass(frozen=True, slots=True)
class RetainedRegionDraw:
    """One visible region and its ordered generic draw values."""

    owner_id: int
    owner_generation: int
    region_id: int
    logical_x: int
    logical_y: int
    logical_cols: int
    logical_rows: int
    clip_x: int
    clip_y: int
    clip_cols: int
    clip_rows: int
    z_order: int
    clipped: bool
    draws: tuple[RetainedDraw, ...]
    # A MODAL region is a modal scope (RETAINED-1 section 9).  The control
    # IDs of this region's draws that a visible modal region above it makes
    # inactive: they take no input, and a renderer may show them dimmed.
    modal: bool = False
    inactive_controls: frozenset[int] = frozenset()
    ground: bool = False

    def __post_init__(self) -> None:
        for name in ("owner_id", "owner_generation", "region_id"):
            object.__setattr__(
                self,
                name,
                _integer(name, getattr(self, name), minimum=1, maximum=UINT64_MAX),
            )
        for name, minimum, maximum in (
            ("logical_x", INT32_MIN, INT32_MAX),
            ("logical_y", INT32_MIN, INT32_MAX),
            ("logical_cols", 1, UINT32_MAX),
            ("logical_rows", 1, UINT32_MAX),
            ("clip_x", 0, UINT32_MAX),
            ("clip_y", 0, UINT32_MAX),
            ("clip_cols", 0, UINT32_MAX),
            ("clip_rows", 0, UINT32_MAX),
        ):
            object.__setattr__(
                self,
                name,
                _integer(
                    name,
                    getattr(self, name),
                    minimum=minimum,
                    maximum=maximum,
                ),
            )
        object.__setattr__(
            self,
            "z_order",
            _integer("z_order", self.z_order, minimum=INT32_MIN, maximum=INT32_MAX),
        )
        object.__setattr__(self, "clipped", _boolean("clipped", self.clipped))
        clip = (self.clip_x, self.clip_y, self.clip_cols, self.clip_rows)
        if not self.clipped and any(clip):
            raise ValueError("an unclipped draw region must carry a zero clip")
        if self.clipped and (self.clip_cols == 0 or self.clip_rows == 0) and any(clip):
            raise ValueError("an empty draw-region clip must be all zero")
        draws = tuple(self.draws)
        if any(
            not isinstance(
                draw,
                (
                    GlyphRunDraw,
                    PolylineDraw,
                    ImageDraw,
                    PaneDraw,
                    StatusFieldDraw,
                    ScrollbarDraw,
                    DividerDraw,
                    ReadoutDraw,
                    MeterDraw,
                    StatusDraw,
                    PlotDraw,
                    WaveformDraw,
                    MenuBarDraw,
                    TextAreaDraw,
                    TextGridDraw,
                    TabSetDraw,
                    TaskBarDraw,
                    FieldDraw,
                    ItemViewDraw,
                    DocumentDraw,
                    DialogDraw,
                    ButtonDraw,
                ),
            )
            for draw in draws
        ):
            raise TypeError("draws contain a value outside the retained draw vocabulary")
        if tuple(sorted(draws, key=_draw_order_key)) != draws:
            raise ValueError("region draw values are not in back-to-front order")
        object.__setattr__(self, "modal", _boolean("modal", self.modal))
        object.__setattr__(self, "ground", _boolean("ground", self.ground))
        inactive = frozenset(self.inactive_controls)
        semantic_ids = set()
        for draw in draws:
            if not isinstance(draw, _OBJECT_DRAW_TYPES):
                semantic_ids |= _semantic_draw_control_ids(draw)
        if not inactive <= semantic_ids:
            raise ValueError("inactive controls must name this region's semantic draws")
        object.__setattr__(self, "inactive_controls", inactive)
        if any(
            isinstance(draw, PaneDraw) and draw.content_region_id == self.region_id
            for draw in draws
        ):
            raise ValueError("PANE content region must differ from its chrome region")
        object.__setattr__(self, "draws", draws)


def _validate_pane_content_region(chrome_region, content_region, bounds, content):
    """Validate the published viewport without changing either region's geometry."""

    if not content_region.clipped:
        raise ValueError("PANE content region requires an explicit clip")
    if (content_region.z_order, content_region.region_id) <= (
        chrome_region.z_order, chrome_region.region_id
    ):
        raise ValueError("PANE content region must sort after its chrome region")
    # All-zero clips represent empty viewports, including off-screen panes.
    if content_region.clip_cols == 0:
        return
    left = chrome_region.logical_x + bounds.cell_x + content.cell_x
    top = chrome_region.logical_y + bounds.cell_y + content.cell_y
    if (
        content_region.clip_x < left
        or content_region.clip_y < top
        or content_region.clip_x + content_region.clip_cols > left + content.cell_cols
        or content_region.clip_y + content_region.clip_rows > top + content.cell_rows
    ):
        raise ValueError("PANE content-region clip exceeds its content bounds")


@dataclass(frozen=True, slots=True)
class RetainedDrawPlane:
    """The active generic draw plane for one composite revision."""

    retained_initialized: bool
    retained_visible: bool
    regions: tuple[RetainedRegionDraw, ...]
    series: tuple[SeriesHistoryDraw, ...] = ()
    resources: tuple[ImageResourceManifest, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(
            self,
            "retained_initialized",
            _boolean("retained_initialized", self.retained_initialized),
        )
        object.__setattr__(
            self,
            "retained_visible",
            _boolean("retained_visible", self.retained_visible),
        )
        regions = tuple(self.regions)
        if any(not isinstance(region, RetainedRegionDraw) for region in regions):
            raise TypeError("regions must contain only RetainedRegionDraw values")
        if tuple(
            sorted(
                regions,
                key=lambda region: (region.z_order, region.owner_id, region.region_id),
            )
        ) != regions:
            raise ValueError("regions are not in back-to-front order")
        if not self.retained_visible and regions:
            raise ValueError("a hidden retained plane cannot contain draw regions")
        if self.retained_visible and not self.retained_initialized:
            raise ValueError("an uninitialized retained plane cannot be visible")
        regions_by_key = {
            (region.owner_id, region.owner_generation, region.region_id): region
            for region in regions
        }
        if len(regions_by_key) != len(regions):
            raise ValueError("draw region identities are duplicated")
        series = tuple(self.series)
        if any(not isinstance(history, SeriesHistoryDraw) for history in series):
            raise TypeError("series must contain only SeriesHistoryDraw values")
        if tuple(sorted(series, key=lambda history: history.key)) != series:
            raise ValueError("series histories are not in owner/series order")
        series_by_key = {history.key: history for history in series}
        if len(series_by_key) != len(series):
            raise ValueError("series history identities are duplicated")
        if not self.retained_visible and series:
            raise ValueError("a hidden retained plane cannot contain series histories")
        resources = tuple(self.resources)
        if any(
            not isinstance(resource, ImageResourceManifest)
            for resource in resources
        ):
            raise TypeError(
                "resources must contain only ImageResourceManifest values"
            )
        if tuple(sorted(resources, key=lambda resource: resource.key)) != resources:
            raise ValueError("IMAGE resource manifests are not in owner/resource order")
        resources_by_key = {
            resource.resource_key: resource for resource in resources
        }
        if len(resources_by_key) != len(resources):
            raise ValueError("IMAGE resource manifest identities are duplicated")
        if not self.retained_visible and resources:
            raise ValueError(
                "a hidden retained plane cannot contain IMAGE resource manifests"
            )
        control_ids_by_owner: dict[tuple[int, int], set[int]] = {}
        object_ids_by_owner: dict[tuple[int, int], set[int]] = {}
        pane_content_keys: set[tuple[int, int, int]] = set()
        referenced_series: set[tuple[int, int, int]] = set()
        referenced_resources: set[tuple[int, int, int]] = set()
        for region in regions:
            owner = region.owner_id, region.owner_generation
            owner_control_ids = control_ids_by_owner.setdefault(owner, set())
            owner_object_ids = object_ids_by_owner.setdefault(owner, set())
            for draw in region.draws:
                if isinstance(draw, PaneDraw):
                    content_key = (*owner, draw.content_region_id)
                    if content_key in pane_content_keys:
                        raise ValueError("a content region has multiple PANE draws")
                    pane_content_keys.add(content_key)
                    content_region = regions_by_key.get(content_key)
                    # Hidden regions are omitted by projection. Their absence
                    # cannot grant visible contents any unverified authority.
                    if content_region is not None:
                        _validate_pane_content_region(
                            region, content_region, draw.bounds, draw.content_bounds
                        )
                if isinstance(draw, (PlotDraw, WaveformDraw)):
                    key = region.owner_id, region.owner_generation, draw.series_id
                    if key not in series_by_key:
                        raise ValueError("series consumer has no copied history")
                    referenced_series.add(key)
                if isinstance(draw, ImageDraw):
                    key = (
                        region.owner_id,
                        region.owner_generation,
                        draw.resource_id,
                    )
                    if key not in resources_by_key:
                        raise ValueError("IMAGE draw has no exact resource manifest")
                    referenced_resources.add(key)
                if isinstance(draw, _OBJECT_DRAW_TYPES):
                    if draw.object_id in owner_object_ids:
                        raise ValueError("owner object IDs are duplicated")
                    owner_object_ids.add(draw.object_id)
                    continue
                draw_control_ids = _semantic_draw_control_ids(draw)
                if owner_control_ids & draw_control_ids:
                    raise ValueError("owner semantic control IDs are duplicated")
                owner_control_ids.update(draw_control_ids)
        if referenced_series != set(series_by_key):
            raise ValueError("draw plane contains an unreferenced series history")
        if referenced_resources != set(resources_by_key):
            raise ValueError(
                "draw plane contains an unreferenced IMAGE resource manifest"
            )
        object.__setattr__(self, "regions", regions)
        object.__setattr__(self, "series", series)
        object.__setattr__(self, "resources", resources)


def _effectively_visible(
    definition: ObjectDefinition,
    objects,
) -> bool:
    """Resolve object/group visibility iteratively without native recursion."""

    current = definition
    visited: set[int] = set()
    while True:
        if not current.visible:
            return False
        parent_id = current.parent_object_id
        if parent_id == 0:
            return True
        if parent_id in visited:
            raise RetainedViewError("retained object graph contains a cycle")
        visited.add(parent_id)
        parent = objects.get(parent_id)
        if parent is None:
            raise RetainedViewError("retained object refers to a missing parent")
        if parent.owner != definition.owner or parent.region_id != definition.region_id:
            raise RetainedViewError("retained object parent crosses owner or region scope")
        if not isinstance(parent.body, GroupBody):
            raise RetainedViewError("retained object parent is not a GROUP")
        current = parent


def _object_parent_bounds(
    definition: ObjectDefinition,
    objects,
) -> tuple[ObjectBounds, ...]:
    """Copy the root-to-leaf GROUP bounds path for one visible object."""

    current = definition
    reverse_path: list[ObjectBounds] = []
    visited: set[int] = set()
    while current.parent_object_id:
        parent_id = current.parent_object_id
        if parent_id in visited:
            raise RetainedViewError("retained object graph contains a cycle")
        visited.add(parent_id)
        parent = objects.get(parent_id)
        if parent is None:
            raise RetainedViewError("retained object refers to a missing parent")
        if parent.owner != definition.owner or parent.region_id != definition.region_id:
            raise RetainedViewError("retained object parent crosses owner or region scope")
        if not isinstance(parent.body, GroupBody):
            raise RetainedViewError("retained object parent is not a GROUP")
        reverse_path.append(parent.bounds)
        current = parent
    return tuple(
        ObjectBounds(
            bounds.cell_x,
            bounds.cell_y,
            bounds.cell_cols,
            bounds.cell_rows,
        )
        for bounds in reversed(reverse_path)
    )


def _validate_owner_scope(owner_scene: OwnerScene, owner_key: int, view) -> None:
    owner = owner_scene.owner
    cell = view.cell
    assert cell is not None
    if not isinstance(owner, OwnerIdentity):
        raise RetainedViewError("retained owner scene has an invalid authority")
    try:
        normalized_owner_key = _integer(
            "owner map key",
            owner_key,
            minimum=1,
            maximum=UINT64_MAX,
        )
    except (TypeError, ValueError) as exc:
        raise RetainedViewError(f"retained owner map key is invalid: {exc}") from exc
    if normalized_owner_key != owner.owner_id:
        raise RetainedViewError("retained owner map key does not match owner identity")
    if (
        owner.session_id != cell.session_id
        or owner.presentation_epoch != view.presentation_epoch
    ):
        raise RetainedViewError("retained owner is outside the composite scope")


_ValidatedControl = tuple[
    ControlDefinition,
    ControlKind,
    ControlState,
    SemanticTextContent | ItemViewContent | FieldContent | DocumentContent | None,
]
_ValidatedControlMap = dict[int, _ValidatedControl]


def _validate_control_value(
    definition: ControlDefinition,
) -> tuple[ControlKind, ControlState, SemanticTextContent | ItemViewContent | FieldContent | DocumentContent | None]:
    if isinstance(definition.kind, bool):
        raise TypeError("control kind must not be bool")
    try:
        kind = ControlKind(definition.kind)
    except (TypeError, ValueError) as exc:
        raise ValueError("control kind is not a CONTROL-1 kind") from exc
    state = _control_state(
        "control state",
        definition.state,
        kind,
        visible_draw=False,
    )
    for name, minimum, maximum in (
        ("control_id", 1, UINT64_MAX),
        ("region_id", 1, UINT64_MAX),
        ("parent_control_id", 0, UINT64_MAX),
        ("order", 0, UINT32_MAX),
        ("z_order", INT32_MIN, INT32_MAX),
    ):
        _integer(
            name,
            getattr(definition, name),
            minimum=minimum,
            maximum=maximum,
        )
    label = _control_text("control label", definition.label, nonempty=False)
    shortcut = _control_text(
        "control shortcut",
        definition.shortcut,
        nonempty=False,
    )
    bounds = definition.bounds
    if bounds is not None:
        if not isinstance(bounds, ObjectBounds):
            raise TypeError("control bounds must be ObjectBounds or None")
        bounds = ObjectBounds(
            bounds.cell_x,
            bounds.cell_y,
            bounds.cell_cols,
            bounds.cell_rows,
        )
    content = definition.content
    validate_control_shape(
        kind=kind,
        state=state,
        z_order=definition.z_order,
        parent_control_id=definition.parent_control_id,
        order=definition.order,
        bounds=bounds,
        label=label,
        shortcut=shortcut,
        content=content,
    )
    return kind, state, content


def _validate_control_graph(
    owner_scene: OwnerScene,
) -> tuple[
    _ValidatedControlMap,
    dict[int, tuple[int, ...]],
    dict[int, tuple[int, ...]],
]:
    controls = owner_scene.controls
    if not isinstance(controls, Mapping):
        raise RetainedViewError("retained control collection is not a map")

    validated: _ValidatedControlMap = {}
    for control_key, definition in controls.items():
        if not isinstance(definition, ControlDefinition):
            raise RetainedViewError("retained control map contains an invalid value")
        try:
            normalized_key = _integer(
                "control map key",
                control_key,
                minimum=1,
                maximum=UINT64_MAX,
            )
            kind, state, content = _validate_control_value(definition)
        except (AttributeError, TypeError, ValueError) as exc:
            raise RetainedViewError(f"retained control value is invalid: {exc}") from exc
        if normalized_key != definition.control_id:
            raise RetainedViewError(
                "retained control map key does not match control identity"
            )
        if definition.owner != owner_scene.owner:
            raise RetainedViewError("retained control owner identity is invalid")
        if definition.region_id not in owner_scene.regions:
            raise RetainedViewError("retained control refers to a missing region")
        validated[normalized_key] = definition, kind, state, content

    children: dict[int, list[int]] = {}
    sibling_orders: set[tuple[int, int]] = set()
    open_menu_by_bar: set[int] = set()
    selected_menu_by_bar: set[int] = set()
    selected_item_by_menu: set[int] = set()
    selected_tab_by_tabset: set[int] = set()
    selected_task_by_bar: set[int] = set()
    roots_by_region: dict[int, list[int]] = {}
    root_kinds = ROOT_CONTROL_KINDS
    expected_parent = {
        ControlKind.MENU: ControlKind.MENU_BAR,
        ControlKind.MENU_ITEM: ControlKind.MENU,
        ControlKind.MENU_SEPARATOR: ControlKind.MENU,
        ControlKind.TAB: ControlKind.TABSET,
        ControlKind.TASK: ControlKind.TASKBAR,
        ControlKind.LAUNCHER: ControlKind.TASKBAR,
    }
    for control_id, (definition, kind, state, _) in validated.items():
        if kind in root_kinds:
            roots_by_region.setdefault(definition.region_id, []).append(control_id)
            continue
        parent = validated.get(definition.parent_control_id)
        expected_kind = expected_parent[kind]
        if parent is None or parent[1] is not expected_kind:
            raise RetainedViewError(
                f"retained {kind.name} parent is not a live {expected_kind.name}"
            )
        parent_definition = parent[0]
        if parent_definition.region_id != definition.region_id:
            raise RetainedViewError("retained control parent crosses region scope")
        order_key = definition.parent_control_id, definition.order
        if order_key in sibling_orders:
            raise RetainedViewError("retained control sibling order is duplicated")
        sibling_orders.add(order_key)
        children.setdefault(definition.parent_control_id, []).append(control_id)

        if kind is ControlKind.MENU:
            if state & ControlState.OPEN:
                if definition.parent_control_id in open_menu_by_bar:
                    raise RetainedViewError("retained MENU_BAR has multiple open menus")
                open_menu_by_bar.add(definition.parent_control_id)
            if state & ControlState.SELECTED:
                if definition.parent_control_id in selected_menu_by_bar:
                    raise RetainedViewError(
                        "retained MENU_BAR has multiple selected menus"
                    )
                selected_menu_by_bar.add(definition.parent_control_id)
        elif kind is ControlKind.MENU_ITEM and state & ControlState.SELECTED:
            if definition.parent_control_id in selected_item_by_menu:
                raise RetainedViewError("retained MENU has multiple selected items")
            selected_item_by_menu.add(definition.parent_control_id)
        elif kind is ControlKind.TAB and state & ControlState.SELECTED:
            if definition.parent_control_id in selected_tab_by_tabset:
                raise RetainedViewError("retained TABSET has multiple selected tabs")
            selected_tab_by_tabset.add(definition.parent_control_id)

        elif kind is ControlKind.TASK and state & ControlState.SELECTED:
            if definition.parent_control_id in selected_task_by_bar:
                raise RetainedViewError("retained TASKBAR has multiple selected tasks")
            selected_task_by_bar.add(definition.parent_control_id)

    for root_id, child_ids in children.items():
        root, root_kind, _, _ = validated[root_id]
        if root_kind is ControlKind.TASKBAR:
            assert root.bounds is not None
            try:
                _validate_task_bounds(root.bounds, (
                    validated[child_id][0].bounds for child_id in child_ids
                ))
            except (AttributeError, TypeError, ValueError) as exc:
                raise RetainedViewError(f"retained TASKBAR geometry is invalid: {exc}") from exc

    ordered_children = {
        parent_id: tuple(
            sorted(
                control_ids,
                key=lambda control_id: (
                    validated[control_id][0].order,
                    control_id,
                ),
            )
        )
        for parent_id, control_ids in children.items()
    }
    ordered_roots = {
        region_id: tuple(
            sorted(
                control_ids,
                key=lambda control_id: (
                    validated[control_id][0].z_order,
                    control_id,
                ),
            )
        )
        for region_id, control_ids in roots_by_region.items()
    }
    return validated, ordered_children, ordered_roots


def _project_menu_bar(
    root_id: int,
    controls: _ValidatedControlMap,
    children: dict[int, tuple[int, ...]],
) -> MenuBarDraw:
    root, root_kind, root_state, _ = controls[root_id]
    if root_kind is not ControlKind.MENU_BAR or root.bounds is None:
        raise RetainedViewError("semantic root is not a bounded MENU_BAR")

    menus: list[MenuDraw] = []
    for menu_id in children.get(root_id, ()):
        menu, menu_kind, menu_state, _ = controls[menu_id]
        if menu_kind is not ControlKind.MENU:
            raise RetainedViewError("semantic MENU_BAR child is not a MENU")
        if not menu_state & ControlState.VISIBLE:
            continue

        entries: list[MenuEntryDraw] = []
        if menu_state & ControlState.OPEN:
            for entry_id in children.get(menu_id, ()):
                entry, entry_kind, entry_state, _ = controls[entry_id]
                if not entry_state & ControlState.VISIBLE:
                    continue
                if entry_kind is ControlKind.MENU_ITEM:
                    entries.append(
                        MenuItemDraw(
                            control_id=entry.control_id,
                            state=entry_state,
                            order=entry.order,
                            label=entry.label,
                            shortcut=entry.shortcut,
                        )
                    )
                elif entry_kind is ControlKind.MENU_SEPARATOR:
                    entries.append(
                        MenuSeparatorDraw(
                            control_id=entry.control_id,
                            state=entry_state,
                            order=entry.order,
                        )
                    )
                else:
                    raise RetainedViewError("semantic MENU child is not a menu entry")
        menus.append(
            MenuDraw(
                control_id=menu.control_id,
                state=menu_state,
                order=menu.order,
                label=menu.label,
                entries=tuple(entries),
            )
        )

    return MenuBarDraw(
        control_id=root.control_id,
        state=root_state,
        order=root.order,
        z_order=root.z_order,
        bounds=root.bounds,
        menus=tuple(menus),
    )


def _project_text_root(
    root_id: int,
    controls: _ValidatedControlMap,
) -> TextAreaDraw | TextGridDraw:
    root, kind, state, content = controls[root_id]
    if root.bounds is None or content is None:
        raise RetainedViewError(f"semantic {kind.name} root is incomplete")
    draw_type = {
        ControlKind.TEXT_AREA: TextAreaDraw,
        ControlKind.TEXT_GRID: TextGridDraw,
    }.get(kind)
    if draw_type is None:
        raise RetainedViewError("semantic text root has the wrong control kind")
    return draw_type(
        control_id=root.control_id,
        state=state,
        order=root.order,
        z_order=root.z_order,
        bounds=root.bounds,
        content=content,
    )


def _project_item_view(
    root_id: int,
    controls: _ValidatedControlMap,
) -> ItemViewDraw:
    root, kind, state, content = controls[root_id]
    if kind is not ControlKind.ITEM_VIEW or root.bounds is None or content is None:
        raise RetainedViewError("semantic root is not a bounded ITEM_VIEW")
    return ItemViewDraw(
        control_id=root.control_id,
        state=state,
        order=root.order,
        z_order=root.z_order,
        bounds=root.bounds,
        content=content,
    )


def _project_document(
    root_id: int,
    controls: _ValidatedControlMap,
) -> DocumentDraw:
    root, kind, state, content = controls[root_id]
    if kind is not ControlKind.DOCUMENT or root.bounds is None or content is None:
        raise RetainedViewError("semantic root is not a bounded DOCUMENT")
    return DocumentDraw(
        control_id=root.control_id,
        state=state,
        order=root.order,
        z_order=root.z_order,
        bounds=root.bounds,
        content=content,
    )


def _project_tabset(
    root_id: int,
    controls: _ValidatedControlMap,
    children: dict[int, tuple[int, ...]],
) -> TabSetDraw:
    root, kind, state, _ = controls[root_id]
    if kind is not ControlKind.TABSET or root.bounds is None:
        raise RetainedViewError("semantic root is not a bounded TABSET")
    tabs: list[TabDraw] = []
    for tab_id in children.get(root_id, ()):
        tab, tab_kind, tab_state, _ = controls[tab_id]
        if tab_kind is not ControlKind.TAB:
            raise RetainedViewError("semantic TABSET child is not a TAB")
        if not tab_state & ControlState.VISIBLE:
            continue
        tabs.append(
            TabDraw(
                control_id=tab.control_id,
                state=tab_state,
                order=tab.order,
                label=tab.label,
                shortcut=tab.shortcut,
            )
        )
    return TabSetDraw(
        control_id=root.control_id,
        state=state,
        order=root.order,
        z_order=root.z_order,
        bounds=root.bounds,
        tabs=tuple(tabs),
    )


def _project_taskbar(
    root_id: int,
    controls: _ValidatedControlMap,
    children: dict[int, tuple[int, ...]],
) -> TaskBarDraw:
    root, kind, state, _ = controls[root_id]
    if kind is not ControlKind.TASKBAR or root.bounds is None:
        raise RetainedViewError("semantic root is not a bounded TASKBAR")
    tasks = []
    for task_id in children.get(root_id, ()):
        task, task_kind, task_state, _ = controls[task_id]
        if task_kind not in (ControlKind.TASK, ControlKind.LAUNCHER):
            raise RetainedViewError("semantic TASKBAR child is not a TASK or LAUNCHER")
        if task_state & ControlState.VISIBLE:
            tasks.append(TaskDraw(
                control_id=task.control_id, kind=task_kind, state=task_state,
                order=task.order, bounds=task.bounds, label=task.label, shortcut=task.shortcut,
            ))
    return TaskBarDraw(
        control_id=root.control_id, state=state, order=root.order,
        z_order=root.z_order, bounds=root.bounds, tasks=tuple(tasks),
    )


def _project_field(root_id: int, controls: _ValidatedControlMap) -> FieldDraw:
    root, kind, state, content = controls[root_id]
    if kind is not ControlKind.FIELD or root.bounds is None or not isinstance(content, FieldContent):
        raise RetainedViewError("semantic root is not a bounded FIELD")
    return FieldDraw(
        control_id=root.control_id, state=state, order=root.order,
        z_order=root.z_order, bounds=root.bounds, label=root.label, content=content,
    )


def _project_dialog(root_id: int, controls: _ValidatedControlMap) -> DialogDraw:
    root, kind, state, content = controls[root_id]
    if kind is not ControlKind.DIALOG or root.bounds is None or not isinstance(
            content, DialogContent):
        raise RetainedViewError("semantic root is not a bounded DIALOG")
    return DialogDraw(
        control_id=root.control_id, state=state, order=root.order,
        z_order=root.z_order, bounds=root.bounds, title=root.label, content=content,
    )


def _project_button(root_id: int, controls: _ValidatedControlMap) -> ButtonDraw:
    root, kind, state, content = controls[root_id]
    if kind is not ControlKind.BUTTON or root.bounds is None or not isinstance(
            content, ButtonContent):
        raise RetainedViewError("semantic root is not a bounded BUTTON")
    return ButtonDraw(
        control_id=root.control_id, state=state, order=root.order,
        z_order=root.z_order, bounds=root.bounds, label=root.label,
        shortcut=root.shortcut, content=content,
    )


def _project_semantic_root(
    root_id: int,
    controls: _ValidatedControlMap,
    children: dict[int, tuple[int, ...]],
) -> SemanticRootDraw:
    kind = controls[root_id][1]
    if kind is ControlKind.MENU_BAR:
        return _project_menu_bar(root_id, controls, children)
    if kind in (ControlKind.TEXT_AREA, ControlKind.TEXT_GRID):
        return _project_text_root(root_id, controls)
    if kind is ControlKind.TABSET:
        return _project_tabset(root_id, controls, children)
    if kind is ControlKind.ITEM_VIEW:
        return _project_item_view(root_id, controls)
    if kind is ControlKind.TASKBAR:
        return _project_taskbar(root_id, controls, children)
    if kind is ControlKind.FIELD:
        return _project_field(root_id, controls)
    if kind is ControlKind.DOCUMENT:
        return _project_document(root_id, controls)
    if kind is ControlKind.DIALOG:
        return _project_dialog(root_id, controls)
    if kind is ControlKind.BUTTON:
        return _project_button(root_id, controls)
    raise RetainedViewError(f"semantic root has unsupported kind {kind.name}")


def _index_pinned_image_resources(
    view: CompositeTerminalView,
) -> dict[tuple[int, int, int], RGBAResource]:
    """Index exact active resource pins without copying their pixel bytes."""

    pinned: dict[tuple[int, int, int], RGBAResource] = {}
    for resource in view.resources:
        if not isinstance(resource, RGBAResource):
            raise RetainedViewError(
                "composite IMAGE pins contain a non-resource value"
            )
        owner = resource.owner
        if (
            owner.session_id != view.cell.session_id
            or owner.presentation_epoch != view.presentation_epoch
        ):
            raise RetainedViewError("composite IMAGE pin is outside display scope")
        key = owner.owner_id, owner.owner_generation, resource.resource_id
        prior = pinned.setdefault(key, resource)
        if prior is not resource:
            raise RetainedViewError(
                "composite IMAGE pins conflict for one exact resource identity"
            )
    return pinned


def _require_pinned_image_resource(
    pinned: Mapping[tuple[int, int, int], RGBAResource],
    owner: OwnerIdentity,
    resource_id: int,
) -> RGBAResource:
    key = owner.owner_id, owner.owner_generation, resource_id
    resource = pinned.get(key)
    if resource is None:
        if any(
            candidate.resource_id == resource_id
            for candidate in pinned.values()
        ):
            raise RetainedViewError(
                "visible IMAGE resource pin belongs to the wrong exact owner"
            )
        raise RetainedViewError("visible IMAGE has no exact pinned resource")
    if resource.owner != owner or resource.resource_id != resource_id:
        raise RetainedViewError(
            "visible IMAGE resource pin belongs to the wrong exact owner"
        )
    return resource


def _image_resource_manifest(resource: RGBAResource) -> ImageResourceManifest:
    owner = resource.owner
    return ImageResourceManifest(
        owner_id=owner.owner_id,
        owner_generation=owner.owner_generation,
        resource_id=resource.resource_id,
        format=resource.format,
        width=resource.width,
        height=resource.height,
        byte_length=resource.byte_length,
    )


def project_composite_draw_plane(
    view: CompositeTerminalView,
) -> tuple[DisplayScope, RetainedDrawPlane]:
    """Project one exact composite to generic renderer draw values.

    A physically visible unsupported drawing object is rejected. Invisible
    regions, objects, and group cascades do not become draw commands. The
    hidden rebuild target is intentionally never visited.
    """

    if not isinstance(view, CompositeTerminalView):
        raise TypeError("view must be CompositeTerminalView")
    if not isinstance(view.geometry, TerminalGeometry):
        raise TypeError("composite geometry must be TerminalGeometry")
    cell = view.cell
    if cell is None:
        raise RetainedViewError("a display composite requires the CELL plane")
    if not isinstance(cell, TerminalView):
        raise TypeError("composite CELL plane must be TerminalView")
    if (
        cell.presentation_epoch != view.presentation_epoch
        or cell.cols != view.geometry.cols
        or cell.rows != view.geometry.rows
    ):
        raise RetainedViewError("CELL plane does not match composite scope or geometry")
    if cell.revision > view.revision:
        raise RetainedViewError("CELL plane revision exceeds composite revision")

    retained = view.retained
    if retained is not None:
        if not isinstance(retained, SceneModelState):
            raise TypeError("composite retained plane must be SceneModelState or None")
        if retained.geometry != view.geometry:
            raise RetainedViewError("retained plane does not match composite geometry")
        if retained.revision > view.revision:
            raise RetainedViewError("retained plane revision exceeds composite revision")
        if not isinstance(retained.active, RetainedScene) or not isinstance(
            retained.active.owners,
            Mapping,
        ):
            raise RetainedViewError("retained active target is not a scene map")

    scope = DisplayScope(
        attachment_epoch=cell.attachment_epoch,
        session_id=cell.session_id,
        presentation_epoch=view.presentation_epoch,
        model_revision=view.revision,
        geometry_generation=view.geometry.generation,
        cell_revision=cell.revision,
        retained_revision=None if retained is None else retained.revision,
    )
    if retained is None:
        return scope, RetainedDrawPlane(False, False, ())
    if retained.retained_visible and not retained.retained_initialized:
        raise RetainedViewError("retained state is visible before initialization")
    if not retained.retained_visible:
        return scope, RetainedDrawPlane(
            retained.retained_initialized,
            False,
            (),
        )

    pinned_resources = _index_pinned_image_resources(view)
    projected_regions: list[RetainedRegionDraw] = []
    projected_series: dict[tuple[int, int, int], SeriesHistoryDraw] = {}
    projected_resources: dict[
        tuple[int, int, int], ImageResourceManifest
    ] = {}
    for owner_key, owner_scene in retained.active.owners.items():
        if not isinstance(owner_scene, OwnerScene):
            raise RetainedViewError("retained scene contains an invalid owner value")
        _validate_owner_scope(owner_scene, owner_key, view)
        owner = owner_scene.owner
        if not isinstance(owner_scene.regions, Mapping):
            raise RetainedViewError("retained region collection is not a map")
        if not isinstance(owner_scene.objects, Mapping):
            raise RetainedViewError("retained object collection is not a map")
        if not isinstance(owner_scene.series, Mapping):
            raise RetainedViewError("retained series collection is not a map")

        for region_key, region in owner_scene.regions.items():
            if not isinstance(region, RegionDefinition):
                raise RetainedViewError("retained region map contains an invalid value")
            try:
                normalized_region_key = _integer(
                    "region map key",
                    region_key,
                    minimum=1,
                    maximum=UINT64_MAX,
                )
            except (TypeError, ValueError) as exc:
                raise RetainedViewError(
                    f"retained region map key is invalid: {exc}"
                ) from exc
            if normalized_region_key != region.region_id or region.owner != owner:
                raise RetainedViewError("retained region map or owner identity is invalid")
            if region.geometry_generation != view.geometry.generation:
                raise RetainedViewError("retained region geometry stamp is stale")
            try:
                region.validate_geometry(view.geometry)
            except (TypeError, ValueError) as exc:
                raise RetainedViewError(str(exc)) from exc

        pane_content_regions: set[int] = set()
        for object_key, definition in owner_scene.objects.items():
            if not isinstance(definition, ObjectDefinition):
                raise RetainedViewError("retained object map contains an invalid value")
            try:
                normalized_object_key = _integer(
                    "object map key",
                    object_key,
                    minimum=1,
                    maximum=UINT64_MAX,
                )
            except (TypeError, ValueError) as exc:
                raise RetainedViewError(
                    f"retained object map key is invalid: {exc}"
                ) from exc
            if normalized_object_key != definition.object_id or definition.owner != owner:
                raise RetainedViewError("retained object map or owner identity is invalid")
            if definition.region_id not in owner_scene.regions:
                raise RetainedViewError("retained object refers to a missing region")
            if isinstance(definition.body, PaneBody):
                body = definition.body
                content_region = owner_scene.regions.get(body.content_region_id)
                if content_region is None or content_region.owner != owner:
                    raise RetainedViewError("PANE has no exact-owner content region")
                if body.content_region_id in pane_content_regions:
                    raise RetainedViewError("a content region has multiple panes")
                pane_content_regions.add(body.content_region_id)
                try:
                    validate_pane_shape(
                        body, bounds=definition.bounds,
                        region_id=definition.region_id,
                        parent_object_id=definition.parent_object_id,
                        visible=definition.visible,
                    )
                    _validate_pane_content_region(
                        owner_scene.regions[definition.region_id], content_region,
                        definition.bounds, body.content_bounds,
                    )
                except (TypeError, ValueError) as exc:
                    raise RetainedViewError(str(exc)) from exc

        for series_key, definition in owner_scene.series.items():
            if not isinstance(definition, SeriesDefinition):
                raise RetainedViewError("retained series map contains an invalid value")
            try:
                normalized_series_key = _integer(
                    "series map key",
                    series_key,
                    minimum=1,
                    maximum=UINT64_MAX,
                )
            except (TypeError, ValueError) as exc:
                raise RetainedViewError(
                    f"retained series map key is invalid: {exc}"
                ) from exc
            if normalized_series_key != definition.series_id or definition.owner != owner:
                raise RetainedViewError("retained series map or owner identity is invalid")

        controls, control_children, control_roots = _validate_control_graph(owner_scene)
        for region in owner_scene.regions.values():
            if not region.visible:
                continue
            draws: list[RetainedDraw] = []
            for definition in owner_scene.objects.values():
                if definition.region_id != region.region_id:
                    continue
                if not _effectively_visible(definition, owner_scene.objects):
                    continue
                if isinstance(definition.body, GroupBody):
                    continue
                parent_bounds = _object_parent_bounds(
                    definition,
                    owner_scene.objects,
                )
                bounds = definition.bounds
                body = definition.body
                if isinstance(body, PaneBody):
                    draws.append(
                        PaneDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            content_region_id=body.content_region_id,
                            content_bounds=body.content_bounds,
                            title=body.title,
                            focused=body.focused,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, StatusFieldBody):
                    draws.append(
                        StatusFieldDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            label=body.label,
                            value=body.value,
                            label_cols=body.label_cols,
                            severity=body.severity,
                            emphasized=body.emphasized,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, ScrollbarBody):
                    draws.append(
                        ScrollbarDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            orientation=body.orientation,
                            total=body.total,
                            offset=body.offset,
                            visible=body.visible,
                            focused=body.focused,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, DividerBody):
                    draws.append(
                        DividerDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            orientation=body.orientation,
                            emphasized=body.emphasized,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, GlyphRunBody):
                    draws.append(
                        GlyphRunDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            foreground=body.foreground,
                            background=body.background,
                            attributes=body.attributes,
                            text=body.text,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, PolylineBody):
                    draws.append(
                        PolylineDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            points=body.points,
                            stroke_width=body.stroke_width,
                            color=body.color,
                            closed=body.closed,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, ImageBody):
                    resource = _require_pinned_image_resource(
                        pinned_resources,
                        owner,
                        body.resource_id,
                    )
                    manifest = _image_resource_manifest(resource)
                    resource_key = manifest.resource_key
                    prior_manifest = projected_resources.setdefault(
                        resource_key,
                        manifest,
                    )
                    if prior_manifest != manifest:
                        raise RetainedViewError(
                            "visible IMAGE pins disagree on immutable metadata"
                        )
                    draws.append(
                        ImageDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            resource_id=body.resource_id,
                            fit=body.fit,
                            opacity=body.opacity,
                            backdrop=body.backdrop,
                            parent_bounds=parent_bounds,
                            clip=body.clip,
                        )
                    )
                    continue
                if isinstance(body, ReadoutBody):
                    try:
                        utf8_bound = _integer(
                            "owner UTF-8 usage",
                            owner_scene.usage.utf8_bytes,
                            minimum=0,
                            maximum=UINT64_MAX,
                        )
                        text = body.formatted_bytes(
                            min(utf8_bound, UINT32_MAX)
                        ).decode("utf-8", "strict")
                    except (AttributeError, TypeError, ValueError) as exc:
                        raise RetainedViewError(
                            f"READOUT object {definition.object_id} cannot be projected: {exc}"
                        ) from exc
                    draws.append(
                        ReadoutDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            foreground=body.foreground,
                            background=body.background,
                            text=text,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, MeterBody):
                    draws.append(
                        MeterDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            foreground=body.foreground,
                            background=body.background,
                            vertical=body.vertical,
                            show_value=body.show_value,
                            minimum=body.minimum,
                            maximum=body.maximum,
                            value=body.value,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, StatusBody):
                    draws.append(
                        StatusDraw(
                            object_id=definition.object_id,
                            z_order=definition.z_order,
                            bounds=bounds,
                            inactive=body.inactive,
                            active=body.active,
                            value=body.value,
                            shape=body.shape,
                            parent_bounds=parent_bounds,
                        )
                    )
                    continue
                if isinstance(body, (PlotBody, WaveformBody)):
                    series = owner_scene.series.get(body.series_id)
                    if not isinstance(series, SeriesDefinition):
                        raise RetainedViewError(
                            f"{definition.kind.name} object {definition.object_id} "
                            "refers to a missing series"
                        )
                    if series.owner != owner:
                        raise RetainedViewError(
                            f"{definition.kind.name} object {definition.object_id} "
                            "refers to a series outside its owner"
                        )
                    history_key = owner.owner_id, owner.owner_generation, body.series_id
                    if history_key not in projected_series:
                        projected_series[history_key] = SeriesHistoryDraw(
                            owner_id=owner.owner_id,
                            owner_generation=owner.owner_generation,
                            series_id=body.series_id,
                            samples=series.samples,
                        )
                    if isinstance(body, PlotBody):
                        draws.append(
                            PlotDraw(
                                object_id=definition.object_id,
                                z_order=definition.z_order,
                                bounds=bounds,
                                series_id=body.series_id,
                                minimum=body.minimum,
                                maximum=body.maximum,
                                line=body.line,
                                fill=body.fill,
                                fill_to_minimum=body.fill_to_minimum,
                                draw_points=body.draw_points,
                                parent_bounds=parent_bounds,
                            )
                        )
                    else:
                        draws.append(
                            WaveformDraw(
                                object_id=definition.object_id,
                                z_order=definition.z_order,
                                bounds=bounds,
                                series_id=body.series_id,
                                minimum=body.minimum,
                                maximum=body.maximum,
                                trace=body.trace,
                                zero_line=body.zero_line,
                                zero_value=body.zero_value,
                                draw_zero_line=body.draw_zero_line,
                                parent_bounds=parent_bounds,
                            )
                        )
                    continue
                raise RetainedViewError(
                    f"visible {definition.kind.name} object "
                    f"{definition.object_id} is unsupported by draw-plane rendering"
                )
            inactive: set[int] = set()
            for control_id in control_roots.get(region.region_id, ()):
                if controls[control_id][2] & ControlState.VISIBLE:
                    root_draw = _project_semantic_root(
                        control_id,
                        controls,
                        control_children,
                    )
                    draws.append(root_draw)
                    if control_beneath_modal(
                        retained, owner_scene, controls[control_id][0], region
                    ):
                        inactive |= _semantic_draw_control_ids(root_draw)
            draws.sort(key=_draw_order_key)
            projected_regions.append(
                RetainedRegionDraw(
                    owner_id=owner.owner_id,
                    owner_generation=owner.owner_generation,
                    region_id=region.region_id,
                    logical_x=region.logical_x,
                    logical_y=region.logical_y,
                    logical_cols=region.logical_cols,
                    logical_rows=region.logical_rows,
                    clip_x=region.clip_x,
                    clip_y=region.clip_y,
                    clip_cols=region.clip_cols,
                    clip_rows=region.clip_rows,
                    z_order=region.z_order,
                    clipped=region.clipped,
                    draws=tuple(draws),
                    modal=region.modal,
                    inactive_controls=frozenset(inactive),
                    ground=region.ground,
                )
            )

    projected_regions.sort(
        key=lambda region: (region.z_order, region.owner_id, region.region_id)
    )
    return scope, RetainedDrawPlane(
        retained_initialized=retained.retained_initialized,
        retained_visible=True,
        regions=tuple(projected_regions),
        series=tuple(
            projected_series[key] for key in sorted(projected_series)
        ),
        resources=tuple(
            sorted(projected_resources.values(), key=lambda resource: resource.key)
        ),
    )


__all__ = [
    "DisplayScope",
    "DividerDraw",
    "FieldDraw",
    "DialogDraw",
    "ButtonDraw",
    "GlyphRunDraw",
    "ImageDraw",
    "ImageResourceManifest",
    "ItemViewDraw",
    "DocumentDraw",
    "MenuBarDraw",
    "MenuDraw",
    "MenuEntryDraw",
    "MenuItemDraw",
    "MenuSeparatorDraw",
    "MeterDraw",
    "ObjectDraw",
    "PaneDraw",
    "PlotDraw",
    "PolylineDraw",
    "ReadoutDraw",
    "RetainedDraw",
    "RetainedRegionDraw",
    "RetainedDrawPlane",
    "RetainedViewError",
    "ScrollbarDraw",
    "SemanticRootDraw",
    "SeriesHistoryDraw",
    "StatusDraw",
    "StatusFieldDraw",
    "TabDraw",
    "TabSetDraw",
    "TaskBarDraw",
    "TaskDraw",
    "TextAreaDraw",
    "TextGridDraw",
    "WaveformDraw",
    "project_composite_draw_plane",
    "retained_draw_control_ids",
    "retained_draw_key",
    "retained_draw_order",
]
