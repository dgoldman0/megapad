# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Viewer fonts: a primary face and fallbacks, chosen per character.

APT-1-TEXT Section 6 draws a character's display scalars as one glyph
cluster fitted to its one or two cells.  One terminal font rarely has every
script, so a viewer keeps an ordered set of faces: its primary font, then
fallbacks such as Noto Sans CJK, Hebrew, Arabic, Symbols, and Color Emoji.
The first face with a glyph for every visible scalar of a character draws
it; an emoji character tries a color emoji face first.  A character no face
covers shows a box.

``FontSet`` offers the parts of the pygame font interface the painters use
(``render``, ``size``, ``get_linesize``, ``get_height``, and the italic and
bold switches), so it replaces one pygame font wherever that is passed.
Bold and italic use the primary family's real bold, italic, and bold italic
faces when the host has them (``discover_style_fonts``), and are otherwise
synthesized from the regular face, as they are for fallback faces.  In
cell mode each character is fitted to its cells, as the CELL grid, glyph
runs, and text areas need; otherwise each character keeps its face's
advance, as renderer-laid-out labels do.  Glyphs from the primary face are
returned exactly as that face renders them.
"""

from __future__ import annotations

import hashlib
import os
import subprocess
from collections import OrderedDict
from dataclasses import dataclass
from pathlib import Path

from . import text_rules

# Font families a viewer falls back to, in order, when fontconfig has them.
DEFAULT_FALLBACK_FAMILIES = (
    "Noto Sans Mono CJK SC",
    "Noto Sans Hebrew",
    "Noto Sans Arabic",
    "Noto Sans Symbols",
    "Noto Sans Symbols2",
    "Noto Sans Math",
    "Noto Color Emoji",
)


def discover_fallback_fonts(families=DEFAULT_FALLBACK_FAMILIES) -> tuple[Path, ...]:
    """Each family's font file as fontconfig resolves it, in order.

    A family fontconfig can only substitute with another one is left out,
    as is every family when fontconfig is unavailable, so the set holds only
    the faces that were asked for.
    """

    found: list[Path] = []
    for family in families:
        path = _match_font_family(family)
        if path is not None and path not in found:
            found.append(path)
    return tuple(found)


def _match_font_pattern(family: str, pattern: str = "") -> Path | None:
    """Resolve one exact fontconfig family + optional style pattern to its file path."""
    try:
        result = subprocess.run(
            ["fc-match", "-f", "%{file}\n%{family[0]}", family + pattern],
            capture_output=True,
            text=True,
            timeout=5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    path_text, _, resolved = result.stdout.partition("\n")
    if result.returncode != 0 or resolved.strip() != family or not path_text:
        return None
    path = Path(path_text)
    return path if path.is_file() else None


def _match_font_family(family: str) -> Path | None:
    """Resolve one exact fontconfig family to its file path, or None."""
    return _match_font_pattern(family)


_LOOK_FONT_CANDIDATES: dict[str, dict[str, tuple[str, ...]]] = {
    "reference": {"control": ("Inter", "DejaVu Sans", "Liberation Sans")},
    "flowing": {"control": ("Inter", "DejaVu Sans", "Liberation Sans")},
    "console": {
        "control": (
            "Exo 2",
            "Inter Display",
            "Inter",
            "Clear Sans",
            "DejaVu Sans",
            "Liberation Sans",
        ),
        "mono": (
            "IBM Plex Mono",
            "DejaVu Sans Mono",
            "Liberation Mono",
        ),
    },
    "print": {
        "control": (
            "IBM Plex Sans",
            "Inter",
            "Clear Sans",
            "DejaVu Sans",
            "Liberation Sans",
        ),
        "serif": (
            "Literata",
            "DejaVu Serif",
            "Liberation Serif",
        ),
        "mono": (
            "IBM Plex Mono",
            "DejaVu Sans Mono",
            "Liberation Mono",
        ),
    },
}

_LOOK_WEIGHT_PATTERNS: dict[str, dict[str, tuple[str, str]]] = {
    **{
        look: {
            "regular": ("control", ":weight=regular"),
            "medium": ("control", ":weight=medium"),
            "semibold": ("control", ":weight=semibold"),
        } for look in ("reference", "flowing")
    },
    "console": {
        "light": ("control", ":weight=light"),
        "regular": ("control", ":weight=regular"),
        "medium": ("control", ":weight=medium"),
        "semibold": ("control", ":weight=semibold"),
    },
    "print": {
        "regular": ("control", ":weight=regular"),
        "medium": ("control", ":weight=medium"),
        "semibold": ("control", ":weight=semibold"),
        "serif": ("serif", ":weight=semibold"),
        "serif_bold": ("serif", ":weight=bold"),
    },
}

_LOOK_WEIGHT_CACHE: dict[str, dict[str, Path]] = {}
_TYPOGRAPHY_CACHE_MAX = 16
_TYPOGRAPHY_CACHE: OrderedDict[tuple, "LookTypography"] = OrderedDict()


def discover_look_fonts(look: str) -> dict[str, Path]:
    """Discover the best installed font faces for a terminal look.

    Never fails offline or when optional design fonts are absent; returns only
    roles that matched an installed face via fontconfig.
    """
    candidates = _LOOK_FONT_CANDIDATES.get(look)
    if not candidates:
        return {}
    resolved: dict[str, Path] = {}
    for role, families in candidates.items():
        for family in families:
            path = _match_font_family(family)
            if path is not None:
                resolved[role] = path
                break
    return resolved


def discover_look_font_weights(look: str) -> dict[str, Path]:
    """Discover cached per-weight face files for a terminal look."""
    cached = _LOOK_WEIGHT_CACHE.get(look)
    if cached is not None:
        return dict(cached)
    candidates = _LOOK_FONT_CANDIDATES.get(look)
    patterns = _LOOK_WEIGHT_PATTERNS.get(look)
    if not candidates or not patterns:
        return {}
    chosen_family: dict[str, str] = {}
    for role, families in candidates.items():
        for family in families:
            if _match_font_family(family) is not None:
                chosen_family[role] = family
                break
    resolved: dict[str, Path] = {}
    for weight_key, (role, pattern) in patterns.items():
        family = chosen_family.get(role)
        if not family:
            continue
        path = _match_font_pattern(family, pattern) or _match_font_family(family)
        if path is not None:
            resolved[weight_key] = path
    _LOOK_WEIGHT_CACHE[look] = dict(resolved)
    return resolved


@dataclass(frozen=True, slots=True)
class LookTypography:
    """Host-only type sizes and weights for one appearance."""

    title: object
    menu: object
    tab: object
    body: object
    body_strong: object
    meta: object
    popup: object
    popup_strong: object
    taskbar: object
    taskbar_strong: object
    serif: object


def resolve_look_typography(
    pygame_module,
    control_font,
    cell_height: int,
    look: str,
) -> LookTypography:
    """Return a cached multi-size/weight LookTypography ramp, or fallback to CONTROL_FONT."""
    if look not in _LOOK_FONT_CANDIDATES or not isinstance(control_font, FontSet):
        return LookTypography(
            title=control_font,
            menu=control_font,
            tab=control_font,
            body=control_font,
            body_strong=control_font,
            meta=control_font,
            popup=control_font,
            popup_strong=control_font,
            taskbar=control_font,
            taskbar_strong=control_font,
            serif=control_font,
        )
    primary_path = control_font.faces[0].path
    fallback_paths = tuple(face.path for face in control_font.faces[1:])
    key = (id(pygame_module), look, cell_height, primary_path, fallback_paths)
    cached = _TYPOGRAPHY_CACHE.get(key)
    if cached is not None:
        _TYPOGRAPHY_CACHE.move_to_end(key)
        return cached
    weights = discover_look_font_weights(look)
    reg_path = weights.get("regular", primary_path)
    med_path = weights.get("medium", reg_path)
    semi_path = weights.get("semibold", med_path)
    light_path = weights.get("light", reg_path)
    serif_path = weights.get("serif_bold") or weights.get("serif") or semi_path
    bold_styles = {"bold": semi_path} if semi_path != reg_path else {}

    def make(path: Path, px: int, *, with_bold: bool = False) -> FontSet:
        styles = bold_styles if (with_bold and path != semi_path) else {}
        return FontSet(
            pygame_module,
            path,
            max(9, px),
            fallback_paths,
            cells=False,
            styles=styles,
        )

    if look == "console":
        title_px = max(14, int(round(cell_height * 1.05)))
        menu_px = max(11, int(round(cell_height * 0.62)))
        tab_px = max(11, int(round(cell_height * 0.68)))
        body_px = max(12, int(round(cell_height * 0.78)))
        meta_px = max(11, int(round(cell_height * 0.66)))
        popup_px = max(12, int(round(cell_height * 0.78)))
        taskbar_px = max(11, int(round(cell_height * 0.62)))
        title_f = make(light_path, title_px)
        menu_f = make(med_path, menu_px, with_bold=True)
        tab_f = make(reg_path, tab_px, with_bold=True)
        body_f = make(reg_path, body_px, with_bold=True)
        body_strong_f = make(semi_path, body_px)
        meta_f = make(med_path, meta_px)
        popup_f = make(reg_path, popup_px, with_bold=True)
        popup_strong_f = make(semi_path, popup_px)
        taskbar_f = make(med_path, taskbar_px, with_bold=True)
        taskbar_strong_f = make(semi_path, taskbar_px)
        rack = LookTypography(
            title=title_f,
            menu=menu_f,
            tab=tab_f,
            body=body_f,
            body_strong=body_strong_f,
            meta=meta_f,
            popup=popup_f,
            popup_strong=popup_strong_f,
            taskbar=taskbar_f,
            taskbar_strong=taskbar_strong_f,
            serif=title_f,
        )
    else:
        compact = look != "print"
        title_px = max(13, round(cell_height * (0.78 if compact else 0.84)))
        menu_px = max(12, round(cell_height * (0.70 if compact else 0.76)))
        tab_px = max(12, round(cell_height * (0.71 if compact else 0.76)))
        body_px = max(12, round(cell_height * (0.74 if compact else 0.78)))
        meta_px = max(11, round(cell_height * 0.66))
        popup_px = max(13, int(round(cell_height * 0.84)))
        taskbar_px = max(12, int(round(cell_height * 0.72)))
        serif_px = max(14, int(round(cell_height * 1.00)))
        title_f = make(semi_path, title_px)
        menu_f = make(med_path, menu_px, with_bold=True)
        tab_f = make(reg_path, tab_px, with_bold=True)
        body_f = make(med_path, body_px, with_bold=True)
        body_strong_f = make(semi_path, body_px)
        meta_f = make(reg_path, meta_px)
        popup_f = make(med_path, popup_px, with_bold=True)
        popup_strong_f = make(semi_path, popup_px)
        taskbar_f = make(med_path, taskbar_px, with_bold=True)
        taskbar_strong_f = make(semi_path, taskbar_px)
        serif_f = make(serif_path, serif_px)
        rack = LookTypography(
            title=title_f,
            menu=menu_f,
            tab=tab_f,
            body=body_f,
            body_strong=body_strong_f,
            meta=meta_f,
            popup=popup_f,
            popup_strong=popup_strong_f,
            taskbar=taskbar_f,
            taskbar_strong=taskbar_strong_f,
            serif=serif_f,
        )
    while len(_TYPOGRAPHY_CACHE) >= _TYPOGRAPHY_CACHE_MAX:
        _TYPOGRAPHY_CACHE.popitem(last=False)
    _TYPOGRAPHY_CACHE[key] = rack
    return rack


# fontconfig patterns for the styled faces of one family.
_STYLE_PATTERNS = (
    ("bold", ":weight=bold", True, False),
    ("italic", ":slant=italic", False, True),
    ("bold_italic", ":weight=bold:slant=italic", True, True),
)


def discover_style_fonts(primary: str | Path) -> dict[str, Path]:
    """The bold, italic, and bold italic faces of PRIMARY's family, as
    fontconfig resolves them.

    A style fontconfig can only answer with another family, or with a face
    that is not actually bold or slanted, is left out, as is every style
    when fontconfig is unavailable.
    """

    try:
        query = subprocess.run(
            ["fc-query", "-f", "%{family[0]}\n", str(primary)],
            capture_output=True,
            text=True,
            timeout=5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return {}
    family = query.stdout.split("\n", 1)[0].strip()
    if query.returncode != 0 or not family:
        return {}
    found: dict[str, Path] = {}
    for name, pattern, bold, italic in _STYLE_PATTERNS:
        try:
            result = subprocess.run(
                ["fc-match", "-f", "%{file}\n%{family[0]}\n%{weight}\n%{slant}",
                 family + pattern],
                capture_output=True,
                text=True,
                timeout=5,
                check=False,
            )
        except (OSError, subprocess.SubprocessError):
            return found
        fields = result.stdout.split("\n")
        if result.returncode != 0 or len(fields) < 4:
            continue
        path_text, resolved, weight, slant = (field.strip() for field in fields[:4])
        try:
            heavy = float(weight) >= 180
            slanted = float(slant) > 0
        except ValueError:
            continue
        path = Path(path_text)
        if (
            resolved == family
            and heavy == bold
            and slanted == italic
            and path.is_file()
            and path.resolve() != Path(primary).resolve()
        ):
            found[name] = path
    return found


def font_sha256(path: str | Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as stream:
        for block in iter(lambda: stream.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


@dataclass(slots=True)
class _Face:
    path: Path
    font: object              # pygame.font.Font
    coverage: object          # pygame.freetype.Font of the same file
    bitmap: bool              # fixed-size strikes only, as color emoji are
    primary: bool


class FontSet:
    """An ordered set of faces that draws each character with the first
    face that has it."""

    def __init__(
        self,
        pygame_module,
        primary: str | Path | None,
        size: int,
        fallbacks=(),
        *,
        cells: bool = True,
        styles=None,
    ) -> None:
        import pygame.freetype as freetype

        if not freetype.get_init():
            freetype.init()
        self.pygame = pygame_module
        self.cells = cells
        self.size_points = size
        if primary is None:
            # The system's face for the kind of text, else pygame's own.
            primary = pygame_module.font.match_font("monospace" if cells else "sans")
            if primary is None:
                primary = os.path.join(
                    os.path.dirname(pygame_module.__file__),
                    pygame_module.font.get_default_font(),
                )
        primary_path = Path(primary)
        primary_font = pygame_module.font.Font(str(primary_path), size)
        primary_coverage = freetype.Font(str(primary_path), size)
        self.cell_width = max(1, primary_font.size("M")[0])
        self.cell_height = max(1, primary_font.get_linesize())
        self.faces = [_Face(primary_path, primary_font, primary_coverage, False, True)]
        for path in fallbacks:
            face = self._fallback_face(Path(path), size)
            if face is not None:
                self.faces.append(face)
        # The primary family's real styled faces, by (bold, italic).
        if styles is None:
            styles = discover_style_fonts(primary_path)
        self.style_paths: dict[tuple[bool, bool], Path] = {}
        self._styled: dict[tuple[bool, bool], object] = {}
        for name, _pattern, bold, italic in _STYLE_PATTERNS:
            path = styles.get(name)
            if path is None:
                continue
            try:
                self._styled[(bold, italic)] = pygame_module.font.Font(str(path), size)
            except (OSError, pygame_module.error):
                continue
            self.style_paths[(bold, italic)] = Path(path)
        self._choice: dict[str, _Face | None] = {}
        self._italic = False
        self._bold = False

    def _fallback_face(self, path: Path, size: int) -> _Face | None:
        import pygame.freetype as freetype

        try:
            coverage = freetype.Font(str(path), size)
        except (OSError, self.pygame.error):
            return None
        if not coverage.scalable:
            # Color emoji come in fixed strikes; draw the first and scale
            # each glyph into its cells.
            sizes = coverage.get_sizes()
            if not sizes:
                return None
            strike = int(sizes[0][0])
            coverage = freetype.Font(str(path), strike)
            return _Face(path, self.pygame.font.Font(str(path), strike), coverage, True, False)
        # A scalable fallback is sized so its lines fit the primary's.
        probe = self.pygame.font.Font(str(path), size)
        fitted = max(1, size * self.cell_height // max(1, probe.get_linesize()))
        font = probe if fitted >= size else self.pygame.font.Font(str(path), fitted)
        return _Face(path, font, coverage, False, False)

    # -- the pygame font interface ----------------------------------------

    def get_linesize(self) -> int:
        return self.cell_height

    def get_height(self) -> int:
        return self.cell_height

    def get_italic(self) -> bool:
        return self._italic

    def set_italic(self, value: bool) -> None:
        self._italic = bool(value)
        self._apply_style()

    def get_bold(self) -> bool:
        return self._bold

    def set_bold(self, value: bool) -> None:
        self._bold = bool(value)
        self._apply_style()

    def _apply_style(self) -> None:
        """Synthesize the style on every scalable face except a primary face
        whose real styled face will draw it."""

        real = (self._bold, self._italic) in self._styled
        for face in self.faces:
            if face.bitmap:
                continue
            synthetic = not (face.primary and real)
            face.font.set_bold(self._bold and synthetic)
            face.font.set_italic(self._italic and synthetic)

    def size(self, text: str) -> tuple[int, int]:
        width = sum(self._advance(character) for character in self._characters(text))
        return width, self.cell_height

    def render(self, text: str, antialias: bool, color, background=None):
        characters = self._characters(text)
        if len(characters) == 1:
            return self._render_character(characters[0], antialias, color)
        surfaces = [
            self._render_character(character, antialias, color) for character in characters
        ]
        advances = [self._advance(character) for character in characters]
        line = self.pygame.Surface(
            (max(1, sum(advances)), self.cell_height), flags=self.pygame.SRCALPHA
        )
        x = 0
        for surface, advance in zip(surfaces, advances):
            line.blit(surface, (x, 0))
            x += advance
        return line

    def files(self) -> tuple[tuple[str, str], ...]:
        """Each face's file and its SHA-256, primary first and its styled
        faces after the fallbacks, for evidence."""

        paths = [face.path for face in self.faces] + [
            self.style_paths[key] for key in sorted(self.style_paths)
        ]
        return tuple((str(path), font_sha256(path)) for path in paths)

    # -- faces and glyphs -------------------------------------------------

    @staticmethod
    def _characters(text: str) -> list[str]:
        if text.isascii():
            return list(text)
        return text_rules.characters(text, keep_tab=True)

    def face_for(self, character: str) -> _Face | None:
        """The face that draws CHARACTER, or None when no face has it."""

        if character in self._choice:
            return self._choice[character]
        chosen = None
        if character.isascii():
            chosen = self.faces[0]
        else:
            scalars = [ord(scalar) for scalar in character]
            visible = [
                cp for cp in scalars
                if not text_rules.default_ignorable(text_rules.props(cp))
            ] or scalars[:1]
            first = text_rules.props(scalars[0])
            emoji = text_rules.char_width(character) == 2 and (
                text_rules.extended_pictographic(first)
                or text_rules.gcb(first) == text_rules.GCB_RI
            )
            faces = sorted(self.faces, key=lambda face: not face.bitmap) if emoji else self.faces
            for face in faces:
                if self._covers(face, visible):
                    chosen = face
                    break
        self._choice[character] = chosen
        return chosen

    @staticmethod
    def _covers(face: _Face, scalars: list[int]) -> bool:
        metrics = face.coverage.get_metrics("".join(map(chr, scalars)))
        return bool(metrics) and all(metric is not None for metric in metrics)

    def _cells_of(self, character: str) -> int:
        return max(1, text_rules.char_width(character)) if not character.isascii() else 1

    def _advance(self, character: str) -> int:
        if self.cells:
            return self._cells_of(character) * self.cell_width
        face = self.face_for(character)
        if face is None:
            return max(1, self.cell_height * 3 // 5)
        width, height = face.font.size(character)
        if face.bitmap and height > self.cell_height:
            return max(1, width * self.cell_height // height)
        return max(1, width)

    def _render_character(self, character: str, antialias: bool, color):
        face = self.face_for(character)
        box_width = self._advance(character)
        if face is None:
            return self._missing_box(box_width, color)
        rgb = tuple(color)[:3]
        font = face.font
        if face.primary and (self._bold or self._italic):
            font = self._styled.get((self._bold, self._italic), font)
        glyph = font.render(character, antialias, rgb)
        if face.primary and (not self.cells or glyph.get_width() <= box_width):
            return glyph
        return self._fit(glyph, box_width)

    def _fit(self, glyph, box_width: int):
        """GLYPH scaled down to fit a box BOX_WIDTH by one line, centred."""

        width, height = glyph.get_size()
        box_height = self.cell_height
        if width > box_width or height > box_height:
            scale_num, scale_den = min(
                (box_width, max(1, width)), (box_height, max(1, height)),
                key=lambda ratio: ratio[0] / ratio[1],
            )
            width = max(1, width * scale_num // scale_den)
            height = max(1, height * scale_num // scale_den)
            scale = (
                self.pygame.transform.smoothscale
                if glyph.get_bitsize() in (24, 32)
                else self.pygame.transform.scale
            )
            glyph = scale(glyph, (width, height))
        box = self.pygame.Surface((box_width, box_height), flags=self.pygame.SRCALPHA)
        box.blit(glyph, ((box_width - width) // 2, (box_height - height) // 2))
        return box

    def _missing_box(self, box_width: int, color):
        """A character no face has shows an outlined box in its cells."""

        box = self.pygame.Surface((box_width, self.cell_height), flags=self.pygame.SRCALPHA)
        inset = self.pygame.Rect(0, 0, box_width, self.cell_height).inflate(-2, -4)
        if inset.width > 0 and inset.height > 0:
            self.pygame.draw.rect(box, tuple(color)[:3], inset, 1)
        return box
