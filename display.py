# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""
Megapad-64 GUI Display
========================
Full-featured emulator GUI built on pygame.

Features:
  - Menu bar: File (Load/Save snapshot, Quit), Machine (Reset, Pause/Resume),
    View (Terminal / Graphics / Debug)
  - Tab bar for Terminal (VT100) and Graphics (framebuffer) views
  - Debug panel: registers, flags, disassembly, memory view
  - Status bar: cycles, speed (MIPS), core state, FPS
  - Keyboard pass-through to UART
  - Fail-closed snapshot controls pending a complete timeline format
  - Window resizing

Usage (programmatic):
    from display import FramebufferDisplay
    disp = FramebufferDisplay(sys_emu)
    disp.start()       # launches background thread
    ...                 # run emulator normally
    disp.stop()         # clean shutdown

Usage (CLI):
    python cli.py --bios bios.asm --storage sample.img --display
"""

from __future__ import annotations

import os
import threading
import time
from collections import deque
from pathlib import Path
from typing import TYPE_CHECKING, Optional

from diskutil import MP64FS, FTYPE_NAMES, FTYPE_FREE, FTYPE_DIR
from rich_terminal import text_rules

if TYPE_CHECKING:
    from emulator.system import MegapadSystem

# Memory map constants (must match system.py)
HBW_BASE = 0xFFD0_0000
EXT_MEM_BASE = 0x0010_0000
VRAM_BASE = 0xFF00_0000

# Virtual terminal defaults
TERM_COLS = 80
TERM_ROWS = 30

# Grid attribute bits above the SGR bits: a wide character's lead cell and
# the continuation cell to its right (APT-1-TEXT Section 6).  A continuation
# cell's text is empty; a lead cell's text is its whole character.
ATTR_WIDE = 0x100
ATTR_CONTINUATION = 0x200
_PAIR_BITS = ATTR_WIDE | ATTR_CONTINUATION
CURSOR_BLINK_MS = 530    # cursor blink interval

# Base (unscaled) chrome sizes — multiplied by ui_scale in FramebufferDisplay
_BASE_MENU_HEIGHT = 24
_BASE_TAB_HEIGHT = 28
_BASE_STATUS_HEIGHT = 22

# Native scanout is deliberately non-blocking with respect to CPU execution.
# A busy result means "keep the previous surface for this frame"; it must not
# fall through to raw NumPy views of memory that the CPU may be writing.
_FRAMEBUFFER_RENDER_BUSY = "CPUState framebuffer render is busy"


def _framebuffer_display_config(fb) -> tuple[int, int, int, int]:
    """Return enable, width, height, and mode from one scalar snapshot."""
    snapshot = getattr(fb, "snapshot", None)
    if callable(snapshot):
        (
            _base,
            width,
            height,
            _stride,
            mode,
            enable,
            _vsync_count,
            _vblank,
            _cycles_per_frame,
        ) = snapshot()
        return int(enable), int(width), int(height), int(mode)
    return int(fb.enable), int(fb.width), int(fb.height), int(fb.mode)


def _framebuffer_host_present(fb) -> None:
    """Observe host presentation without changing guest framebuffer state."""
    _ = fb


# ── Color Palette ─────────────────────────────────────────────────────

class Theme:
    """GUI color theme."""
    BG          = (24, 24, 32)
    MENU_BG     = (36, 36, 48)
    MENU_FG     = (200, 200, 210)
    MENU_HI_BG  = (60, 90, 160)
    MENU_HI_FG  = (255, 255, 255)
    MENU_SEP    = (55, 55, 70)
    TAB_BG      = (30, 30, 38)
    TAB_ACTIVE  = (50, 50, 65)
    TAB_FG      = (110, 110, 130)
    TAB_ACTIVE_FG = (220, 220, 240)
    TAB_ACCENT  = (80, 140, 255)
    STATUS_BG   = (36, 36, 48)
    STATUS_FG   = (140, 140, 160)
    STATUS_OK   = (80, 200, 120)
    STATUS_WARN = (220, 180, 60)
    STATUS_ERR  = (220, 80, 80)
    DROPDOWN_BG = (42, 42, 56)
    DROPDOWN_FG = (200, 200, 210)
    DROPDOWN_HI = (60, 90, 160)
    DROPDOWN_BORDER = (70, 70, 90)
    DEBUG_BG    = (28, 28, 36)
    DEBUG_LABEL = (100, 140, 200)
    DEBUG_VALUE = (200, 200, 220)
    DEBUG_ADDR  = (120, 180, 120)
    DEBUG_HEX   = (180, 180, 200)
    DEBUG_ASCII = (140, 140, 160)
    DEBUG_PC    = (255, 220, 80)
    DIALOG_BG   = (40, 40, 52)
    DIALOG_FG   = (200, 200, 220)
    DIALOG_BTN  = (60, 100, 180)
    DIALOG_BTN_FG = (255, 255, 255)


# ── Virtual Terminal ──────────────────────────────────────────────────


# Glyph-cache entry holding, per cell size, whether each character's raster
# fits inside one cell.  Distinct from the (character, colour) glyph keys.
_GLYPH_FITS_KEY = object()
# Glyph-cache entry holding the widest and tallest glyph, in pixels, that
# was drawn with that cache.
_GLYPH_EXTENT_KEY = object()


def glyph_extent(cache: dict) -> tuple[int, int]:
    """The widest and tallest glyph, in pixels, drawn with a glyph cache."""

    return cache.get(_GLYPH_EXTENT_KEY, (0, 0))


# Block elements U+2580..U+259F are drawn as exact rectangles, so cells that
# build a picture from them meet with no gap a font's glyph would leave.  Each
# entry lists the parts the foreground fills, as eighths of the cell: (left,
# top, right, bottom).  The shades blend the foreground over the background.
_QUADRANTS = {
    "ul": (0, 0, 4, 4), "ur": (4, 0, 8, 4), "ll": (0, 4, 4, 8), "lr": (4, 4, 8, 8),
}
_BLOCK_ELEMENTS = {
    "\u2580": ((0, 0, 8, 4),),
    **{chr(0x2580 + n): ((0, 8 - n, 8, 8),) for n in range(1, 9)},
    **{chr(0x2588 + n): ((0, 0, 8 - n, 8),) for n in range(1, 8)},
    "\u2590": ((4, 0, 8, 8),),
    "\u2594": ((0, 0, 8, 1),),
    "\u2595": ((7, 0, 8, 8),),
    **{
        chr(code): tuple(_QUADRANTS[part] for part in parts)
        for code, parts in (
            (0x2596, ("ll",)), (0x2597, ("lr",)), (0x2598, ("ul",)),
            (0x2599, ("ul", "ll", "lr")), (0x259A, ("ul", "lr")),
            (0x259B, ("ul", "ur", "ll")), (0x259C, ("ul", "ur", "lr")),
            (0x259D, ("ur",)), (0x259E, ("ur", "ll")), (0x259F, ("ur", "ll", "lr")),
        )
    },
}
_BLOCK_SHADES = {"\u2591": 64, "\u2592": 128, "\u2593": 192}


def _paint_block_element(pygame_module, surface, ch, px, py, width, height,
                         fg_rgb, bg_rgb) -> bool:
    """Paint block element CH exactly into its cell; False for any other
    character."""

    shade = _BLOCK_SHADES.get(ch)
    if shade is not None:
        blend = tuple((f * shade + b * (255 - shade)) // 255
                      for f, b in zip(fg_rgb, bg_rgb))
        pygame_module.draw.rect(surface, blend, (px, py, width, height))
        return True
    parts = _BLOCK_ELEMENTS.get(ch)
    if parts is None:
        return False
    for left, top, right, bottom in parts:
        x0, x1 = px + width * left // 8, px + width * right // 8
        y0, y1 = py + height * top // 8, py + height * bottom // 8
        if x1 > x0 and y1 > y0:
            pygame_module.draw.rect(surface, fg_rgb, (x0, y0, x1 - x0, y1 - y0))
    return True


class VirtualTerminal:
    """VT100-compatible text terminal backed by a character grid.

    Supports:
      - printable ASCII + UTF-8 multibyte characters
      - \\r, \\n, \\t, \\b (BS), \\x7f (DEL)
      - ESC [ <n> ; <m> H/f  (cursor position)
      - ESC [ <n> A/B/C/D    (cursor up/down/right/left)
      - ESC [ <n> E/F         (cursor next/previous line)
      - ESC [ <n> G           (cursor to column)
      - ESC [ <n> J           (erase in display: 0/1/2)
      - ESC [ <n> K           (erase in line: 0/1/2)
      - ESC [ <n> S/T         (scroll up/down)
      - ESC [ <top> ; <bot> r (scroll region / DECSTBM)
      - ESC [ s / ESC [ u     (save / restore cursor)
      - ESC 7 / ESC 8         (DECSC / DECRC — save / restore cursor)
      - ESC [ <n> m           (SGR — bold, dim, italic, underline, blink,
                                reverse, hidden, strikethrough, 16-color,
                                256-color via 38;5;n / 48;5;n,
                                truecolor via 38;2;r;g;b / 48;2;r;g;b)
      - ESC [ ? 25 h/l        (show/hide cursor)
      - ESC [ ? 1049 h/l      (alternate screen buffer)
      - ESC [ ? 1000/1006/2004 h/l (mouse/paste modes — absorbed)
      - ESC [ 6 n             (DSR — reports cursor position)
      - ESC [ 18 t            (reports terminal size)
      - ESC ] ... ST           (OSC sequences — absorbed)
    """

    # Standard 16-color palette (R, G, B)
    COLORS_16 = [
        (0, 0, 0),          # 0 black
        (170, 0, 0),        # 1 red
        (0, 170, 0),        # 2 green
        (170, 85, 0),       # 3 yellow/brown
        (0, 0, 170),        # 4 blue
        (170, 0, 170),      # 5 magenta
        (0, 170, 170),      # 6 cyan
        (170, 170, 170),    # 7 white (light gray)
        (85, 85, 85),       # 8 bright black (dark gray)
        (255, 85, 85),      # 9 bright red
        (85, 255, 85),      # 10 bright green
        (255, 255, 85),     # 11 bright yellow
        (85, 85, 255),      # 12 bright blue
        (255, 85, 255),     # 13 bright magenta
        (85, 255, 255),     # 14 bright cyan
        (255, 255, 255),    # 15 bright white
    ]

    # Full xterm 256-color palette (built once at class level)
    COLORS: list[tuple[int, int, int]] = []

    @staticmethod
    def _build_256_palette() -> list[tuple[int, int, int]]:
        """Build the standard xterm 256-color palette."""
        pal: list[tuple[int, int, int]] = []
        # 0-15: standard 16 colors
        pal.extend(VirtualTerminal.COLORS_16)
        # 16-231: 6×6×6 color cube
        levels = [0, 95, 135, 175, 215, 255]
        for r in range(6):
            for g in range(6):
                for b in range(6):
                    pal.append((levels[r], levels[g], levels[b]))
        # 232-255: grayscale ramp
        for i in range(24):
            v = 8 + i * 10
            pal.append((v, v, v))
        return pal

    # Default foreground/background as RGB
    _DEFAULT_FG = COLORS_16[7]     # light gray
    _DEFAULT_BG = COLORS_16[0]     # black

    def __init__(self, cols: int = TERM_COLS, rows: int = TERM_ROWS,
                 uart_inject: 'callable | None' = None):
        self.cols = cols
        self.rows = rows
        self.cx = 0        # cursor column
        self.cy = 0        # cursor row
        # Colors stored as RGB tuples
        self.fg: tuple[int, int, int] = self._DEFAULT_FG
        self.bg: tuple[int, int, int] = self._DEFAULT_BG
        # SGR attributes
        self.bold = False
        self.dim = False
        self.italic = False
        self.underline = False
        self.blink = False
        self.reverse = False
        self.hidden = False
        self.strikethrough = False
        self.cursor_visible = True

        # Scroll region (0-based, inclusive). Full screen by default.
        self._scroll_top = 0
        self._scroll_bottom = rows - 1

        # Saved cursor state (ESC[s / ESC 7)
        self._saved_cx = 0
        self._saved_cy = 0
        self._saved_fg = self._DEFAULT_FG
        self._saved_bg = self._DEFAULT_BG
        self._saved_attrs = 0   # packed bitmask
        self._saved_pending_wrap = False

        # Alternate screen buffer (ESC[?1049h/l)
        self._alt_grid: list | None = None
        self._alt_cx = 0
        self._alt_cy = 0
        self._alt_fg = self._DEFAULT_FG
        self._alt_bg = self._DEFAULT_BG
        self._alt_attrs = 0
        self._in_alt_screen = False

        # UART inject callback for responding to queries (DSR, etc.)
        self._uart_inject = uart_inject

        # Deferred (pending) wrap flag — standard xterm behavior.
        # When a character is written to the last column, the cursor stays
        # there and wrap is deferred until the next printable character.
        self._pending_wrap = False

        # Character grid: list of rows, each row = list of (char, fg_rgb, bg_rgb, attrs)
        # attrs is a bitmask: 1=bold 2=dim 4=italic 8=underline 16=blink
        #                      32=reverse 64=hidden 128=strikethrough
        self.grid: list[list[tuple[str, tuple, tuple, int]]] = []
        self._clear_grid()

        # Scrollback buffer (lines that scrolled off the top)
        self.scrollback: deque = deque(maxlen=1000)

        # ESC sequence parser state
        # 0=normal, 1=got ESC, 2=got CSI, 3=inside OSC
        self._esc_state = 0
        self._esc_buf = ""
        self._osc_buf = ""       # accumulates OSC payload

        # UTF-8 accumulator
        self._utf8_buf = bytearray()
        self._utf8_remaining = 0   # continuation bytes still expected
        self._utf8_low = 0x80      # accepted range of the next byte
        self._utf8_high = 0xBF

        # The character most recently placed, while further scalars may
        # still join it (APT-1-TEXT Section 3).  Control bytes and cursor
        # motion end it.  A width-0 character is held but takes no cell.
        self._char_open = False
        self._char_text = ""
        self._char_row = 0
        self._char_col = 0
        self._char_width = 0
        self._char_style: tuple[tuple, tuple, int] = (
            self._DEFAULT_FG, self._DEFAULT_BG, 0
        )
        self._segmenter = text_rules.GraphemeSegmenter()

        # Lock for thread safety
        self._lock = threading.Lock()
        self._dirty = True

    def _attrs_mask(self) -> int:
        """Pack current SGR attributes into a bitmask."""
        return ((1 if self.bold else 0) |
                (2 if self.dim else 0) |
                (4 if self.italic else 0) |
                (8 if self.underline else 0) |
                (16 if self.blink else 0) |
                (32 if self.reverse else 0) |
                (64 if self.hidden else 0) |
                (128 if self.strikethrough else 0))

    def _clear_grid(self):
        blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
        self.grid = [
            [blank for _ in range(self.cols)]
            for _ in range(self.rows)
        ]

    def resize(self, cols: int, rows: int):
        """Resize the terminal while preserving overlapping cells."""
        cols = int(cols)
        rows = int(rows)
        if cols <= 0 or rows <= 0:
            raise ValueError("terminal dimensions must be positive")

        with self._lock:
            if cols == self.cols and rows == self.rows:
                return

            old_rows = self.rows
            old_scroll_full = (
                self._scroll_top == 0
                and self._scroll_bottom == old_rows - 1
            )
            blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)

            def resized(grid):
                result = [[blank for _ in range(cols)] for _ in range(rows)]
                if grid is None:
                    return result
                for y in range(min(rows, len(grid))):
                    width = min(cols, len(grid[y]))
                    result[y][:width] = grid[y][:width]
                return result

            self.grid = resized(self.grid)
            if self._alt_grid is not None:
                self._alt_grid = resized(self._alt_grid)

            self.cols = cols
            self.rows = rows
            self._char_open = False
            for grid in (self.grid, self._alt_grid):
                if grid is None:
                    continue
                for row in grid:
                    last = row[cols - 1]
                    if last[3] & ATTR_WIDE:
                        row[cols - 1] = (' ', last[1], last[2],
                                         last[3] & ~_PAIR_BITS)
            self.cx = min(self.cx, cols - 1)
            self.cy = min(self.cy, rows - 1)
            self._saved_cx = min(self._saved_cx, cols - 1)
            self._saved_cy = min(self._saved_cy, rows - 1)
            self._alt_cx = min(self._alt_cx, cols - 1)
            self._alt_cy = min(self._alt_cy, rows - 1)
            self._scroll_top = min(self._scroll_top, rows - 1)
            self._scroll_bottom = (
                rows - 1 if old_scroll_full
                else max(self._scroll_top, min(self._scroll_bottom, rows - 1))
            )
            self._pending_wrap = False
            self._dirty = True

    def write(self, data: bytes | int):
        """Feed raw bytes (or a single int) into the terminal."""
        with self._lock:
            if isinstance(data, int):
                self._process_byte(data)
            else:
                for b in data:
                    self._process_byte(b)
            self._dirty = True

    def _process_byte(self, b: int):
        # ── UTF-8: one U+FFFD per maximal ill-formed subpart ─────
        if self._utf8_remaining > 0:
            if self._utf8_low <= b <= self._utf8_high:
                self._utf8_buf.append(b)
                self._utf8_remaining -= 1
                self._utf8_low, self._utf8_high = 0x80, 0xBF
                if self._utf8_remaining == 0:
                    ch = bytes(self._utf8_buf).decode('utf-8')
                    self._utf8_buf.clear()
                    self._place_char(ch)
                return
            # The subpart ends before this byte, which is processed anew.
            self._utf8_buf.clear()
            self._utf8_remaining = 0
            self._place_char('\ufffd')

        if b >= 0x80:
            if 0xC2 <= b <= 0xDF:
                self._utf8_remaining = 1
                low, high = 0x80, 0xBF
            elif 0xE0 <= b <= 0xEF:
                self._utf8_remaining = 2
                low, high = {0xE0: (0xA0, 0xBF), 0xED: (0x80, 0x9F)}.get(
                    b, (0x80, 0xBF))
            elif 0xF0 <= b <= 0xF4:
                self._utf8_remaining = 3
                low, high = {0xF0: (0x90, 0xBF), 0xF4: (0x80, 0x8F)}.get(
                    b, (0x80, 0xBF))
            else:
                # A stray continuation byte or a byte that never leads.
                self._place_char('\ufffd')
                return
            self._utf8_low, self._utf8_high = low, high
            self._utf8_buf = bytearray([b])
            return

        ch = chr(b)

        # ESC sequence parsing
        if self._esc_state == 1:
            if ch == '[':
                self._esc_state = 2
                self._esc_buf = ""
            elif ch == ']':
                # OSC — Operating System Command (ESC ] ... ST)
                self._esc_state = 3
                self._osc_buf = ""
            elif ch == '7':
                # DECSC — save cursor
                self._save_cursor()
                self._esc_state = 0
            elif ch == '8':
                # DECRC — restore cursor
                self._restore_cursor()
                self._esc_state = 0
            elif ch == '\\':
                # ST (String Terminator) immediately after ESC — ignore
                self._esc_state = 0
            else:
                self._esc_state = 0  # unsupported ESC sequence
            return
        if self._esc_state == 2:
            if ch.isdigit() or ch in ';?':
                self._esc_buf += ch
                return
            # Got final character
            self._handle_csi(self._esc_buf, ch)
            self._esc_state = 0
            return
        if self._esc_state == 3:
            # Inside OSC payload — absorb until ST (ESC \) or BEL (0x07)
            if b == 0x07:
                # BEL terminates OSC
                self._esc_state = 0
            elif ch == '\\' and self._osc_buf.endswith('\x1b'):
                # ESC \ = ST terminates OSC
                self._esc_state = 0
            else:
                self._osc_buf += ch
            return

        # Normal character processing.  A control byte, including the ESC
        # of any sequence, ends the open character.
        if b < 0x20 or b == 0x7F:
            self._char_open = False
        if b == 0x1B:   # ESC
            self._esc_state = 1
            return
        if b == 0x0D:   # CR
            self.cx = 0
            self._pending_wrap = False
            return
        if b == 0x0A:   # LF
            self._pending_wrap = False
            self._line_feed()
            return
        if b == 0x09:   # TAB
            self._pending_wrap = False
            self.cx = min((self.cx // 8 + 1) * 8, self.cols - 1)
            return
        if b == 0x08 or b == 0x7F:  # BS or DEL
            self._pending_wrap = False
            if self.cx > 0:
                self.cx -= 1
                self._release(self.cy, self.cx)
                self.grid[self.cy][self.cx] = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
            return
        if b == 0x07:   # BEL — ignore
            return
        if b < 0x20:    # other control chars — ignore
            return

        # Printable ASCII character
        self._place_char(ch)

    def _place_char(self, ch: str):
        """Place one decoded scalar: it joins the open character or starts
        the next one (APT-1-TEXT Sections 3 to 6)."""
        p = text_rules.props(ord(ch))
        if text_rules.invalid(p):
            ch = '\ufffd'
            p = text_rules.props(0xFFFD)
        if not self._char_open:
            self._segmenter = text_rules.GraphemeSegmenter()
        if not self._segmenter.breaks_before(p) and self._char_open:
            self._char_text += ch
            self._grow_char()
            return
        self._char_open = True
        self._char_text = ch
        self._char_width = 0
        self._char_style = (self.fg, self.bg, self._attrs_mask())
        width = text_rules.char_width(ch)
        if width:
            self._put_char(width)

    def _grow_char(self) -> None:
        """Rewrite the open character after a scalar joined it."""
        width = text_rules.char_width(self._char_text)
        if self._char_width == 0:
            if width:
                self._put_char(width)
            return
        row = self.grid[self._char_row]
        x = self._char_col
        lead = row[x]
        if width == 2 and self._char_width == 1 and x + 1 < self.cols:
            # A flag or emoji presentation widens the character in place.
            self._release(self._char_row, x + 1)
            row[x] = (self._char_text, lead[1], lead[2], lead[3] | ATTR_WIDE)
            row[x + 1] = ("", lead[1], lead[2],
                          (lead[3] & ~_PAIR_BITS) | ATTR_CONTINUATION)
            self._char_width = 2
            if self._pending_wrap:
                return
            self._advance(1)
            return
        # A character that cannot widen at the right edge stays one cell.
        row[x] = (self._char_text, lead[1], lead[2], lead[3])

    def _put_char(self, width: int) -> None:
        """Place the open character at the cursor in ``width`` cells."""
        if self._pending_wrap:
            self._pending_wrap = False
            self.cx = 0
            self._line_feed()
        if width == 2 and self.cx == self.cols - 1:
            if self.cols < 2:
                width = 1
            else:
                # A character never spans rows: a wide one wraps whole.
                self._release(self.cy, self.cx)
                self.grid[self.cy][self.cx] = (
                    ' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
                self.cx = 0
                self._line_feed()
        fg, bg, attrs = self._char_style
        row = self.grid[self.cy]
        self._release(self.cy, self.cx)
        if width == 2:
            self._release(self.cy, self.cx + 1)
            row[self.cx] = (self._char_text, fg, bg, attrs | ATTR_WIDE)
            row[self.cx + 1] = ("", fg, bg, attrs | ATTR_CONTINUATION)
        else:
            row[self.cx] = (self._char_text, fg, bg, attrs)
        self._char_row = self.cy
        self._char_col = self.cx
        self._char_width = width
        self._advance(width)

    def _advance(self, width: int) -> None:
        if self.cx + width < self.cols:
            self.cx += width
        else:
            # At the last column — enter pending wrap state (deferred wrap).
            self.cx = self.cols - 1
            self._pending_wrap = True

    def _release(self, y: int, x: int) -> None:
        """Blank the other half of a wide pair that cell (y, x) belongs to,
        before the cell is overwritten."""
        row = self.grid[y]
        attrs = row[x][3]
        if attrs & ATTR_WIDE and x + 1 < self.cols:
            other = row[x + 1]
            row[x + 1] = (' ', other[1], other[2], other[3] & ~_PAIR_BITS)
        elif attrs & ATTR_CONTINUATION and x > 0:
            other = row[x - 1]
            row[x - 1] = (' ', other[1], other[2], other[3] & ~_PAIR_BITS)

    def _repair_row(self, y: int) -> None:
        """Blank any half of a wide pair whose other half was erased."""
        row = self.grid[y]
        for x, cell in enumerate(row):
            attrs = cell[3]
            if attrs & ATTR_WIDE and (
                x + 1 >= self.cols or not row[x + 1][3] & ATTR_CONTINUATION
            ):
                row[x] = (' ', cell[1], cell[2], attrs & ~_PAIR_BITS)
            elif attrs & ATTR_CONTINUATION and (
                x == 0 or not row[x - 1][3] & ATTR_WIDE
            ):
                row[x] = (' ', cell[1], cell[2], attrs & ~_PAIR_BITS)

    def _save_cursor(self):
        """Save cursor position and attributes (DECSC / ESC[s)."""
        self._saved_cx = self.cx
        self._saved_cy = self.cy
        self._saved_fg = self.fg
        self._saved_bg = self.bg
        self._saved_attrs = self._attrs_mask()
        self._saved_pending_wrap = self._pending_wrap

    def _restore_cursor(self):
        """Restore cursor position and attributes (DECRC / ESC[u)."""
        self._pending_wrap = self._saved_pending_wrap
        self.cx = min(self._saved_cx, self.cols - 1)
        self.cy = min(self._saved_cy, self.rows - 1)
        self.fg = self._saved_fg
        self.bg = self._saved_bg
        a = self._saved_attrs
        self.bold = bool(a & 1)
        self.dim = bool(a & 2)
        self.italic = bool(a & 4)
        self.underline = bool(a & 8)
        self.blink = bool(a & 16)
        self.reverse = bool(a & 32)
        self.hidden = bool(a & 64)
        self.strikethrough = bool(a & 128)

    def _line_feed(self):
        if self.cy == self._scroll_bottom:
            # At bottom of scroll region — scroll the region up
            self._scroll_up()
        elif self.cy < self.rows - 1:
            self.cy += 1

    def _scroll_up(self, n: int = 1):
        """Scroll the scroll region up by n lines."""
        top = self._scroll_top
        bot = self._scroll_bottom
        blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
        for _ in range(min(n, bot - top + 1)):
            old_row = self.grid[top]
            if top == 0:
                self.scrollback.append(old_row)
            for r in range(top, bot):
                self.grid[r] = self.grid[r + 1]
            self.grid[bot] = [blank for _ in range(self.cols)]

    def _scroll_down(self, n: int = 1):
        """Scroll the scroll region down by n lines."""
        top = self._scroll_top
        bot = self._scroll_bottom
        blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
        for _ in range(min(n, bot - top + 1)):
            for r in range(bot, top, -1):
                self.grid[r] = self.grid[r - 1]
            self.grid[top] = [blank for _ in range(self.cols)]

    def _enter_alt_screen(self):
        """Enter alternate screen buffer (ESC[?1049h)."""
        if self._in_alt_screen:
            return
        # Save main screen state
        self._alt_grid = [row[:] for row in self.grid]
        self._alt_cx = self.cx
        self._alt_cy = self.cy
        self._alt_fg = self.fg
        self._alt_bg = self.bg
        self._alt_attrs = self._attrs_mask()
        self._in_alt_screen = True
        self._pending_wrap = False
        # Clear to fresh screen
        self._clear_grid()
        self.cx = self.cy = 0

    def _leave_alt_screen(self):
        """Leave alternate screen buffer (ESC[?1049l)."""
        if not self._in_alt_screen:
            return
        # Restore main screen state
        if self._alt_grid is not None:
            self.grid = self._alt_grid
            self._alt_grid = None
        self.cx = self._alt_cx
        self.cy = self._alt_cy
        self.fg = self._alt_fg
        self.bg = self._alt_bg
        a = self._alt_attrs
        self.bold = bool(a & 1)
        self.dim = bool(a & 2)
        self.italic = bool(a & 4)
        self.underline = bool(a & 8)
        self.blink = bool(a & 16)
        self.reverse = bool(a & 32)
        self.hidden = bool(a & 64)
        self.strikethrough = bool(a & 128)
        self._in_alt_screen = False

    def _handle_csi(self, params: str, cmd: str):
        """Handle CSI (ESC [) sequences."""
        parts = params.split(';') if params else ['']

        def num(idx=0, default=1):
            try:
                return int(parts[idx]) if parts[idx] else default
            except (IndexError, ValueError):
                return default

        if cmd == 'H' or cmd == 'f':
            # Cursor position: ESC[row;colH
            self._pending_wrap = False
            self.cy = max(0, min(num(0, 1) - 1, self.rows - 1))
            self.cx = max(0, min(num(1, 1) - 1, self.cols - 1))
        elif cmd == 'A':
            self._pending_wrap = False
            self.cy = max(0, self.cy - num())
        elif cmd == 'B':
            self._pending_wrap = False
            self.cy = min(self.rows - 1, self.cy + num())
        elif cmd == 'C':
            self._pending_wrap = False
            self.cx = min(self.cols - 1, self.cx + num())
        elif cmd == 'D':
            self._pending_wrap = False
            self.cx = max(0, self.cx - num())
        elif cmd == 'E':
            # Cursor Next Line
            self._pending_wrap = False
            self.cx = 0
            self.cy = min(self.rows - 1, self.cy + num())
        elif cmd == 'F':
            # Cursor Previous Line
            self._pending_wrap = False
            self.cx = 0
            self.cy = max(0, self.cy - num())
        elif cmd == 'G':
            # Cursor Horizontal Absolute (column, 1-based)
            self._pending_wrap = False
            self.cx = max(0, min(num(0, 1) - 1, self.cols - 1))
        elif cmd == 'J':
            self._pending_wrap = False
            n = num(0, 0)
            blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
            if n == 2:
                self._clear_grid()
                self.cx = self.cy = 0
            elif n == 0:
                # Erase from cursor to end of screen
                for x in range(self.cx, self.cols):
                    self.grid[self.cy][x] = blank
                for y in range(self.cy + 1, self.rows):
                    for x in range(self.cols):
                        self.grid[y][x] = blank
                self._repair_row(self.cy)
            elif n == 1:
                # Erase from beginning of screen to cursor
                for y in range(0, self.cy):
                    for x in range(self.cols):
                        self.grid[y][x] = blank
                for x in range(0, self.cx + 1):
                    self.grid[self.cy][x] = blank
                self._repair_row(self.cy)
        elif cmd == 'K':
            n = num(0, 0)
            blank = (' ', self._DEFAULT_FG, self._DEFAULT_BG, 0)
            if n == 0:
                for x in range(self.cx, self.cols):
                    self.grid[self.cy][x] = blank
            elif n == 1:
                for x in range(0, self.cx + 1):
                    self.grid[self.cy][x] = blank
            elif n == 2:
                for x in range(self.cols):
                    self.grid[self.cy][x] = blank
            self._repair_row(self.cy)
        elif cmd == 'S':
            # Scroll Up: ESC[nS
            self._scroll_up(num())
        elif cmd == 'T':
            # Scroll Down: ESC[nT
            self._scroll_down(num())
        elif cmd == 'r':
            # DECSTBM — Set scroll region: ESC[top;botr
            self._pending_wrap = False
            top = num(0, 1) - 1
            bot = num(1, self.rows) - 1
            top = max(0, min(top, self.rows - 1))
            bot = max(top, min(bot, self.rows - 1))
            self._scroll_top = top
            self._scroll_bottom = bot
            # DECSTBM also homes the cursor
            self.cx = 0
            self.cy = 0
        elif cmd == 's':
            # Save cursor position: ESC[s
            self._save_cursor()
        elif cmd == 'u':
            # Restore cursor position: ESC[u
            self._restore_cursor()
        elif cmd == 'm':
            self._handle_sgr(parts)
        elif cmd == 'n':
            # Device Status Report
            if num(0, 0) == 6 and self._uart_inject:
                # DSR — report cursor position (1-based): ESC[row;colR
                resp = f"\x1b[{self.cy + 1};{self.cx + 1}R"
                self._uart_inject(resp.encode('ascii'))
        elif cmd == 't':
            # Terminal size query: ESC[18t → respond ESC[8;rows;colst
            if num(0, 0) == 18 and self._uart_inject:
                resp = f"\x1b[8;{self.rows};{self.cols}t"
                self._uart_inject(resp.encode('ascii'))
        elif cmd == 'h':
            # DEC private mode set
            if params == '?25':
                self.cursor_visible = True
            elif params == '?1049':
                self._enter_alt_screen()
            # Absorb mouse/paste modes silently
            # ?1000, ?1006, ?2004 — no-op
        elif cmd == 'l':
            # DEC private mode reset
            if params == '?25':
                self.cursor_visible = False
            elif params == '?1049':
                self._leave_alt_screen()
            # Absorb mouse/paste modes silently

    def _handle_sgr(self, parts: list[str]):
        """Handle SGR (Select Graphic Rendition) with 256-color support."""
        pal = self.COLORS
        i = 0
        while i < len(parts):
            try:
                code = int(parts[i]) if parts[i] else 0
            except ValueError:
                i += 1
                continue

            if code == 0:
                # Reset all
                self.fg = self._DEFAULT_FG
                self.bg = self._DEFAULT_BG
                self.bold = self.dim = self.italic = False
                self.underline = self.blink = self.reverse = False
                self.hidden = self.strikethrough = False
            elif code == 1:
                self.bold = True
            elif code == 2:
                self.dim = True
            elif code == 3:
                self.italic = True
            elif code == 4:
                self.underline = True
            elif code == 5:
                self.blink = True
            elif code == 7:
                self.reverse = True
            elif code == 8:
                self.hidden = True
            elif code == 9:
                self.strikethrough = True
            elif code == 22:
                self.bold = self.dim = False
            elif code == 23:
                self.italic = False
            elif code == 24:
                self.underline = False
            elif code == 25:
                self.blink = False
            elif code == 27:
                self.reverse = False
            elif code == 28:
                self.hidden = False
            elif code == 29:
                self.strikethrough = False
            elif 30 <= code <= 37:
                self.fg = pal[code - 30]
            elif 40 <= code <= 47:
                self.bg = pal[code - 40]
            elif 90 <= code <= 97:
                self.fg = pal[code - 90 + 8]
            elif 100 <= code <= 107:
                self.bg = pal[code - 100 + 8]
            elif code == 39:
                self.fg = self._DEFAULT_FG
            elif code == 49:
                self.bg = self._DEFAULT_BG
            elif code == 38:
                # Extended foreground: 38;5;n (256-color) or 38;2;r;g;b (truecolor)
                if i + 1 < len(parts):
                    try:
                        mode = int(parts[i + 1])
                    except (ValueError, IndexError):
                        mode = 0
                    if mode == 5 and i + 2 < len(parts):
                        # 256-color palette
                        try:
                            n = int(parts[i + 2])
                            if 0 <= n <= 255:
                                self.fg = pal[n]
                        except (ValueError, IndexError):
                            pass
                        i += 2  # skip '5' and 'n'
                    elif mode == 2 and i + 4 < len(parts):
                        # Truecolor: 38;2;r;g;b
                        try:
                            r = max(0, min(255, int(parts[i + 2])))
                            g = max(0, min(255, int(parts[i + 3])))
                            b = max(0, min(255, int(parts[i + 4])))
                            self.fg = (r, g, b)
                        except (ValueError, IndexError):
                            pass
                        i += 4  # skip '2', 'r', 'g', 'b'
            elif code == 48:
                # Extended background: 48;5;n (256-color) or 48;2;r;g;b (truecolor)
                if i + 1 < len(parts):
                    try:
                        mode = int(parts[i + 1])
                    except (ValueError, IndexError):
                        mode = 0
                    if mode == 5 and i + 2 < len(parts):
                        try:
                            n = int(parts[i + 2])
                            if 0 <= n <= 255:
                                self.bg = pal[n]
                        except (ValueError, IndexError):
                            pass
                        i += 2
                    elif mode == 2 and i + 4 < len(parts):
                        try:
                            r = max(0, min(255, int(parts[i + 2])))
                            g = max(0, min(255, int(parts[i + 3])))
                            b = max(0, min(255, int(parts[i + 4])))
                            self.bg = (r, g, b)
                        except (ValueError, IndexError):
                            pass
                        i += 4
            i += 1

    def render(self, pygame_module, font, cell_w: int, cell_h: int,
               show_cursor: bool = True,
               _cache: dict | None = None,
               covered: bytes | bytearray | None = None) -> 'pygame.Surface':
        """Render the terminal grid to a pygame surface.

        ``covered`` optionally holds one byte per cell, row-major, set where a
        later opaque paint replaces the whole cell box.  Such a cell is
        skipped unless its glyph raster is wider or taller than the cell, in
        which case it is drawn in full so its overhang into a neighbour
        stays exact.  Coverage for other geometry is ignored: drawing every
        cell is always exact.
        """
        with self._lock:
            surf_w = self.cols * cell_w
            surf_h = self.rows * cell_h
            surface = pygame_module.Surface((surf_w, surf_h))
            surface.fill(self._DEFAULT_BG)

            cache = _cache if _cache is not None else {}
            if covered is not None and len(covered) != self.cols * self.rows:
                covered = None
            self._paint_cells(pygame_module, surface, font, cell_w, cell_h,
                              cache, covered, range(self.rows), 0, self.cols)

            # Draw cursor
            if show_cursor and self.cursor_visible:
                cx_px = self.cx * cell_w
                cy_px = self.cy * cell_h
                pygame_module.draw.rect(
                    surface, (255, 255, 255),
                    (cx_px, cy_px + cell_h - 2, cell_w, 2))

            self._dirty = False
        return surface

    def paint_area(self, pygame_module, surface, font, cell_w: int,
                   cell_h: int, area, *, _cache: dict,
                   covered: bytes | bytearray | None = None) -> None:
        """Repaint every cell whose pixels can reach AREA of SURFACE.

        SURFACE holds a frame ``render`` drew with the same ``_cache``.  The
        caller clips SURFACE to AREA, a pixel rectangle, and fills it with
        the default background; inside AREA this then paints exactly what
        ``render`` paints there.  Rows above and columns to the left are
        included as far as any glyph drawn with this cache has reached, and
        a wide character from its lead cell.  The cursor is not painted.
        """
        with self._lock:
            if covered is not None and len(covered) != self.cols * self.rows:
                covered = None
            widest, tallest = glyph_extent(_cache)
            # A cell paints from its own top-left corner: its box spans at
            # most two cells, and its glyph at most WIDEST by TALLEST.
            reach_right = max(2 * cell_w, widest)
            reach_down = max(cell_h, tallest)
            first_row = max(0, (area.top - reach_down) // cell_h + 1)
            last_row = min(self.rows, -(-area.bottom // cell_h))
            first_col = max(0, (area.left - reach_right) // cell_w + 1)
            last_col = min(self.cols, -(-area.right // cell_w))
            if first_row < last_row and first_col < last_col:
                self._paint_cells(pygame_module, surface, font, cell_w, cell_h,
                                  _cache, covered, range(first_row, last_row),
                                  first_col, last_col)

    def _paint_cells(self, pygame_module, surface, font, cell_w: int,
                     cell_h: int, cache: dict, covered, rows,
                     first_col: int, last_col: int) -> None:
        """Paint ROWS in order, each from column FIRST_COL to LAST_COL: all
        of a row's backgrounds, then its glyphs and decorations."""

        fits = cache.setdefault((_GLYPH_FITS_KEY, cell_w, cell_h), {})

        for y in rows:
            row = self.grid[y]
            row_start = y * self.cols
            py = y * cell_h
            # One item per character: its column, its cells, its colors.
            # Backgrounds are all painted before any glyph, so a wide
            # glyph is not cut by the background of its own right half.
            items = []
            for x in range(first_col, last_col):
                cell = row[x]
                attrs = cell[3] if len(cell) > 3 else 0
                if attrs & ATTR_CONTINUATION and x and row[x - 1][3] & ATTR_WIDE:
                    continue
                span = 2 if attrs & ATTR_WIDE and x + 1 < self.cols else 1
                ch = cell[0]
                if covered is not None and all(
                    covered[row_start + x + i] for i in range(span)
                ):
                    if not ch or ch == ' ':
                        continue
                    fit = fits.get((ch, span))
                    if fit is None:
                        width, height = font.render(
                            ch, True, (255, 255, 255)).get_size()
                        fit = width <= span * cell_w and height <= cell_h
                        fits[(ch, span)] = fit
                    if fit:
                        continue
                fg_rgb = cell[1]
                bg_rgb = cell[2]

                # Apply reverse video (swap fg/bg)
                if attrs & 32:
                    fg_rgb, bg_rgb = bg_rgb, fg_rgb

                # Apply bold — brighten foreground by ~40%
                if attrs & 1:
                    fg_rgb = (min(255, int(fg_rgb[0] * 1.4)),
                              min(255, int(fg_rgb[1] * 1.4)),
                              min(255, int(fg_rgb[2] * 1.4)))

                # Apply dim — darken foreground by ~50%
                if attrs & 2:
                    fg_rgb = (fg_rgb[0] // 2,
                              fg_rgb[1] // 2,
                              fg_rgb[2] // 2)
                items.append((x * cell_w, span * cell_w, ch, fg_rgb, bg_rgb, attrs))

            for px, width, _ch, _fg, bg_rgb, _attrs in items:
                if bg_rgb != self._DEFAULT_BG:
                    pygame_module.draw.rect(
                        surface, bg_rgb, (px, py, width, cell_h))

            for px, width, ch, fg_rgb, bg_rgb, attrs in items:
                # Draw character (skip if hidden, space, or empty); a block
                # element is painted as rectangles rather than a glyph.
                if (ch and ch != ' ' and not (attrs & 64)
                        and not _paint_block_element(
                            pygame_module, surface, ch, px, py, width, cell_h,
                            fg_rgb, bg_rgb)):
                    key = (ch, fg_rgb)
                    glyph = cache.get(key)
                    if glyph is None:
                        glyph = font.render(ch, True, fg_rgb)
                        cache[key] = glyph
                        widest, tallest = cache.get(_GLYPH_EXTENT_KEY, (0, 0))
                        cache[_GLYPH_EXTENT_KEY] = (
                            max(widest, glyph.get_width()),
                            max(tallest, glyph.get_height()),
                        )
                    surface.blit(glyph, (px, py))

                # Draw underline
                if attrs & 8:
                    pygame_module.draw.line(
                        surface, fg_rgb,
                        (px, py + cell_h - 1),
                        (px + width - 1, py + cell_h - 1))

                # Draw strikethrough
                if attrs & 128:
                    mid_y = py + cell_h // 2
                    pygame_module.draw.line(
                        surface, fg_rgb,
                        (px, mid_y), (px + width - 1, mid_y))


# Build the 256-color palette once at import time
VirtualTerminal.COLORS = VirtualTerminal._build_256_palette()


# ── Menu System ───────────────────────────────────────────────────────


class MenuItem:
    """A single menu item (label + optional shortcut + callback)."""
    def __init__(self, label: str, callback: callable = None,
                 shortcut: str = "", separator: bool = False,
                 enabled: bool = True, checked: bool = False):
        self.label = label
        self.callback = callback
        self.shortcut = shortcut
        self.separator = separator
        self.enabled = enabled
        self.checked = checked


class Menu:
    """A single dropdown menu (e.g. "File")."""
    def __init__(self, title: str, items: list[MenuItem]):
        self.title = title
        self.items = items


class MenuBar:
    """Top-level menu bar with dropdown menus."""
    def __init__(self, menus: list[Menu]):
        self.menus = menus
        self.active_menu: int = -1  # index of open dropdown, -1 = none
        self._rects: list = []  # (x, w) for each top-level label

    def layout(self, pygame_module, font, win_w: int):
        """Compute positions for each menu title."""
        self._rects = []
        x = 8
        for m in self.menus:
            w = font.size(f" {m.title} ")[0]
            self._rects.append((x, w))
            x += w + 2

    def draw(self, pygame_module, screen, font, win_w: int, menu_h: int = 24):
        """Draw the menu bar and any open dropdown."""
        self._menu_h = menu_h
        # Background
        pygame_module.draw.rect(screen, Theme.MENU_BG,
                                (0, 0, win_w, menu_h))

        # Menu titles
        for i, (m, (x, w)) in enumerate(zip(self.menus, self._rects)):
            active = (i == self.active_menu)
            bg = Theme.MENU_HI_BG if active else Theme.MENU_BG
            fg = Theme.MENU_HI_FG if active else Theme.MENU_FG
            pygame_module.draw.rect(screen, bg, (x, 0, w, menu_h))
            text = font.render(f" {m.title} ", True, fg)
            ty = (menu_h - text.get_height()) // 2
            screen.blit(text, (x, ty))

        # Draw dropdown if active
        if self.active_menu >= 0:
            self._draw_dropdown(pygame_module, screen, font)

    def _draw_dropdown(self, pygame_module, screen, font):
        menu = self.menus[self.active_menu]
        x, _w = self._rects[self.active_menu]
        items = menu.items
        menu_h = getattr(self, '_menu_h', 24)

        # Calculate dropdown dimensions
        item_h = font.get_linesize() + 8
        dd_w = max(240, font.size("Save Snapshot...    Ctrl+S")[0] + 40)
        dd_h = 0
        for item in items:
            dd_h += 1 if item.separator else item_h

        # Draw dropdown background + shadow
        dd_y = menu_h
        # Shadow
        pygame_module.draw.rect(screen, (15, 15, 20),
                                (x + 3, dd_y + 3, dd_w, dd_h))
        pygame_module.draw.rect(screen, Theme.DROPDOWN_BG,
                                (x, dd_y, dd_w, dd_h))
        pygame_module.draw.rect(screen, Theme.DROPDOWN_BORDER,
                                (x, dd_y, dd_w, dd_h), 1)

        # Draw items
        iy = dd_y
        for _idx, item in enumerate(items):
            if item.separator:
                pygame_module.draw.line(screen, Theme.MENU_SEP,
                                        (x + 8, iy), (x + dd_w - 8, iy))
                iy += 1
                continue

            # Highlight on hover
            mouse_pos = pygame_module.mouse.get_pos()
            rect = pygame_module.Rect(x + 1, iy, dd_w - 2, item_h)
            hover = rect.collidepoint(mouse_pos)
            if hover and item.enabled:
                pygame_module.draw.rect(screen, Theme.DROPDOWN_HI, rect)

            fg = Theme.DROPDOWN_FG if item.enabled else Theme.MENU_SEP
            # Check mark
            prefix = "\u2713 " if item.checked else "  "
            text = font.render(prefix + item.label, True, fg)
            screen.blit(text, (x + 8, iy + 4))

            # Shortcut
            if item.shortcut:
                sc = font.render(item.shortcut, True, Theme.MENU_SEP)
                screen.blit(sc, (x + dd_w - sc.get_width() - 10, iy + 4))

            iy += item_h

    def handle_click(self, mx: int, my: int, font=None) -> Optional[callable]:
        """Handle a mouse click. Returns a callback if a menu item was clicked."""
        menu_h = getattr(self, '_menu_h', 24)
        # Click on menu title?
        if my < menu_h:
            for i, (x, w) in enumerate(self._rects):
                if x <= mx < x + w:
                    if self.active_menu == i:
                        self.active_menu = -1  # toggle off
                    else:
                        self.active_menu = i
                    return None
            self.active_menu = -1
            return None

        # Click on dropdown item?
        if self.active_menu >= 0:
            menu = self.menus[self.active_menu]
            x, _w = self._rects[self.active_menu]
            dd_w = max(240, font.size("Save Snapshot...    Ctrl+S")[0] + 40) if font else 240
            item_h = (font.get_linesize() + 8) if font else 24

            iy = menu_h
            for item in menu.items:
                if item.separator:
                    iy += 1
                    continue
                if x <= mx < x + dd_w and iy <= my < iy + item_h:
                    self.active_menu = -1
                    if item.enabled and item.callback:
                        return item.callback
                    return None
                iy += item_h

            self.active_menu = -1
        return None

    def is_open(self) -> bool:
        return self.active_menu >= 0


# ── File Dialogs (native OS via tkinter) ──────────────────────────────

def _tk_dialog(func, **kwargs) -> Optional[str]:
    """Run a tkinter file dialog on a hidden root window.

    Works safely alongside pygame — the Tk root is created, used once,
    then destroyed.  Returns the selected path or None.
    """
    import tkinter as tk
    root = tk.Tk()
    root.withdraw()            # hide the Tk root window
    root.attributes("-topmost", True)   # appear above pygame
    root.update()              #  ensure it's mapped before the dialog
    result = func(**kwargs)
    root.destroy()
    return result if result else None


class SimpleDialog:
    """File / directory pickers using the native OS dialog (tkinter)."""

    @staticmethod
    def file_save(pygame_module, screen, font,
                  default_name: str = "snapshot.mp64") -> Optional[str]:
        """Native Save-File dialog.  Returns path or None."""
        from tkinter import filedialog
        return _tk_dialog(
            filedialog.asksaveasfilename,
            title="Save Snapshot",
            initialfile=default_name,
            defaultextension=".mp64",
            filetypes=[("Megapad-64 Snapshot", "*.mp64"), ("All Files", "*.*")],
        )

    @staticmethod
    def file_open(pygame_module, screen, font,
                  default_name: str = "") -> Optional[str]:
        """Native Open-File dialog.  Returns path or None."""
        from tkinter import filedialog
        return _tk_dialog(
            filedialog.askopenfilename,
            title="Load Snapshot",
            filetypes=[("Megapad-64 Snapshot", "*.mp64"), ("All Files", "*.*")],
        )

    @staticmethod
    def disk_swap(pygame_module, screen, font,
                  current_path: str = "") -> Optional[str]:
        """Native Open-File dialog for picking a disk image."""
        from tkinter import filedialog
        import os
        init_dir = os.path.dirname(current_path) if current_path else "."
        return _tk_dialog(
            filedialog.askopenfilename,
            title="Swap Disk Image",
            initialdir=init_dir,
            filetypes=[("Disk Images", "*.img"), ("All Files", "*.*")],
        )

    @staticmethod
    def pick_directory(pygame_module, screen, font,
                       default: str = "extracted",
                       title: str = "Choose Destination Folder") -> Optional[str]:
        """Native directory picker."""
        from tkinter import filedialog
        return _tk_dialog(
            filedialog.askdirectory,
            title=title,
            initialdir=default,
            mustexist=False,
        )

    # -- Disk file browser (list / extract) --------------------------------

    @staticmethod
    def disk_browser(pygame_module, screen, font,
                     fs: MP64FS) -> Optional[list[str]]:
        """Show a scrollable list of files on the disk image.

        Returns a list of filenames the user chose to extract, or None.
        """
        import pygame

        clock = pygame.time.Clock()
        win_w, win_h = screen.get_size()

        entries = fs.list_files()
        items: list[dict] = []
        for e in entries:
            if e.ftype == FTYPE_FREE:
                continue
            items.append({
                "name": e.name,
                "type": FTYPE_NAMES.get(e.ftype, f"?{e.ftype}"),
                "size": e.used_bytes,
                "sectors": e.total_sectors,
                "selected": False,
                "is_dir": e.ftype == FTYPE_DIR,
            })

        scroll = 0
        row_h = font.get_linesize() + 6
        dw = min(600, win_w - 40)
        max_visible = min(len(items), (win_h - 200) // row_h)
        max_visible = max(4, max_visible)
        dh = 80 + max_visible * row_h + 50
        dx = (win_w - dw) // 2
        dy = max(10, (win_h - dh) // 2)
        header_h = 40

        sel_all = False

        while True:
            for event in pygame.event.get():
                if event.type == pygame.QUIT:
                    return None
                if event.type == pygame.KEYDOWN:
                    if event.key == pygame.K_ESCAPE:
                        return None
                    elif event.key == pygame.K_RETURN:
                        chosen = [it["name"] for it in items if it["selected"]]
                        return chosen if chosen else None
                    elif event.key == pygame.K_a and (
                            pygame.key.get_mods() & pygame.KMOD_CTRL):
                        sel_all = not sel_all
                        for it in items:
                            if not it["is_dir"]:
                                it["selected"] = sel_all
                if event.type == pygame.MOUSEBUTTONDOWN:
                    mx, my = event.pos
                    # Scroll
                    if event.button == 4:  # wheel up
                        scroll = max(0, scroll - 1)
                        continue
                    elif event.button == 5:  # wheel down
                        scroll = min(max(0, len(items) - max_visible),
                                     scroll + 1)
                        continue

                    # Cancel / Extract buttons
                    cancel_rect = pygame.Rect(dx + dw - 200, dy + dh - 42,
                                              90, 28)
                    extract_rect = pygame.Rect(dx + dw - 100, dy + dh - 42,
                                               90, 28)
                    if cancel_rect.collidepoint(mx, my):
                        return None
                    if extract_rect.collidepoint(mx, my):
                        chosen = [it["name"] for it in items
                                  if it["selected"]]
                        return chosen if chosen else None

                    # Row click → toggle selection
                    list_y = dy + header_h + row_h  # after column header
                    for vi in range(max_visible):
                        idx = scroll + vi
                        if idx >= len(items):
                            break
                        ry = list_y + vi * row_h
                        if dx <= mx < dx + dw and ry <= my < ry + row_h:
                            if not items[idx]["is_dir"]:
                                items[idx]["selected"] = not items[idx]["selected"]

            # ── Draw ──────────────────────────────────
            overlay = pygame.Surface((win_w, win_h), pygame.SRCALPHA)
            overlay.fill((0, 0, 0, 140))
            screen.blit(overlay, (0, 0))

            pygame.draw.rect(screen, Theme.DIALOG_BG,
                             (dx, dy, dw, dh), border_radius=8)
            pygame.draw.rect(screen, Theme.DROPDOWN_BORDER,
                             (dx, dy, dw, dh), 1, border_radius=8)

            # Title
            n_sel = sum(1 for it in items if it["selected"])
            title = f"Disk Contents  ({len(items)} files"
            if n_sel:
                title += f", {n_sel} selected"
            title += ")"
            t = font.render(title, True, Theme.DIALOG_FG)
            screen.blit(t, (dx + 14, dy + 10))

            # Column headers
            col_y = dy + header_h
            hdr = font.render(
                f"{'':>3} {'Name':<24} {'Type':<8} {'Size':>8}  {'Sec':>5}",
                True, Theme.DEBUG_LABEL)
            screen.blit(hdr, (dx + 10, col_y))
            pygame.draw.line(screen, Theme.MENU_SEP,
                             (dx + 8, col_y + row_h - 2),
                             (dx + dw - 8, col_y + row_h - 2))

            # Rows
            list_y = col_y + row_h
            for vi in range(max_visible):
                idx = scroll + vi
                if idx >= len(items):
                    break
                it = items[idx]
                ry = list_y + vi * row_h
                # Highlight selected
                if it["selected"]:
                    pygame.draw.rect(screen, (40, 70, 120),
                                     (dx + 4, ry, dw - 8, row_h),
                                     border_radius=3)
                # Hover
                mouse_pos = pygame.mouse.get_pos()
                row_rect = pygame.Rect(dx + 4, ry, dw - 8, row_h)
                if row_rect.collidepoint(mouse_pos):
                    pygame.draw.rect(screen, (50, 50, 70),
                                     row_rect, 1, border_radius=3)

                chk = "\u2713" if it["selected"] else " "
                is_dir = "[dir]" if it["is_dir"] else ""
                line = (f" {chk}  {it['name']:<24} "
                        f"{it['type']:<8} {it['size']:>8}  "
                        f"{it['sectors']:>5}  {is_dir}")
                fg = Theme.DEBUG_ADDR if it["is_dir"] else Theme.DIALOG_FG
                rt = font.render(line, True, fg)
                screen.blit(rt, (dx + 10, ry + 2))

            # Scroll indicator
            if len(items) > max_visible:
                bar_h = max(10, int(dh * max_visible / len(items)))
                bar_y = dy + header_h + int(
                    (dh - header_h - 50) * scroll /
                    max(1, len(items) - max_visible))
                pygame.draw.rect(screen, Theme.MENU_SEP,
                                 (dx + dw - 10, bar_y, 6, bar_h),
                                 border_radius=3)

            # Buttons
            cancel_rect = pygame.Rect(dx + dw - 200, dy + dh - 42, 90, 28)
            extract_rect = pygame.Rect(dx + dw - 100, dy + dh - 42, 90, 28)

            pygame.draw.rect(screen, Theme.MENU_SEP, cancel_rect,
                             border_radius=4)
            ct = font.render("Cancel", True, Theme.DIALOG_FG)
            screen.blit(ct, (cancel_rect.x + (90 - ct.get_width()) // 2,
                             cancel_rect.y + 5))

            btn_col = Theme.DIALOG_BTN if n_sel else Theme.MENU_SEP
            pygame.draw.rect(screen, btn_col, extract_rect,
                             border_radius=4)
            et = font.render("Extract", True, Theme.DIALOG_BTN_FG)
            screen.blit(et, (extract_rect.x + (90 - et.get_width()) // 2,
                             extract_rect.y + 5))

            # Hint
            hint = font.render(
                "Click rows to select, Ctrl+A toggle all, "
                "Enter=extract, Esc=cancel",
                True, Theme.STATUS_FG)
            screen.blit(hint, (dx + 14, dy + dh - 18))

            pygame.display.flip()
            clock.tick(30)


# ── Status Bar ────────────────────────────────────────────────────────


class StatusBar:
    """Bottom status bar showing system metrics."""

    def __init__(self):
        self.cycles = 0
        self.mips = 0.0
        self.fps = 0.0
        self.core_states: list[str] = []
        self.message = ""
        self.message_time = 0.0
        self.paused = False

    def set_message(self, msg: str, duration: float = 3.0):
        self.message = msg
        self.message_time = time.time() + duration

    def draw(self, pygame_module, screen, font, win_w: int, win_h: int, 
             status_h: int = 22):
        y = win_h - status_h
        pygame_module.draw.rect(screen, Theme.STATUS_BG,
                                (0, y, win_w, status_h))
        pygame_module.draw.line(screen, Theme.MENU_SEP,
                                (0, y), (win_w, y))

        x_off = 8

        ty = y + (status_h - font.get_linesize()) // 2

        # Paused indicator
        if self.paused:
            pt = font.render(" PAUSED ", True, Theme.DIALOG_BTN_FG, Theme.STATUS_WARN)
            screen.blit(pt, (x_off, ty))
            x_off += pt.get_width() + 8

        # Core state indicators
        for i, state in enumerate(self.core_states[:4]):
            color = Theme.STATUS_OK if state == "run" else (
                Theme.STATUS_WARN if state == "idle" else Theme.STATUS_ERR)
            ct = font.render(f"C{i}:{state}", True, color)
            screen.blit(ct, (x_off, ty))
            x_off += ct.get_width() + 8

        # Separator
        sep_t = font.render("|", True, Theme.MENU_SEP)
        screen.blit(sep_t, (x_off, ty))
        x_off += sep_t.get_width() + 6

        # Cycles
        cyc_t = font.render(f"Cycles: {self.cycles:,}", True, Theme.STATUS_FG)
        screen.blit(cyc_t, (x_off, ty))
        x_off += cyc_t.get_width() + 8

        # MIPS
        if self.mips > 0:
            mips_t = font.render(f"{self.mips:.1f} MIPS", True,
                                 Theme.STATUS_OK if self.mips > 1 else Theme.STATUS_FG)
            screen.blit(mips_t, (x_off, ty))

        # Right side: message + FPS
        right_parts = []
        if time.time() < self.message_time:
            right_parts.append(self.message)
        right_parts.append(f"FPS: {self.fps:.0f}")
        right_text = "  |  ".join(right_parts)
        rt = font.render(right_text, True, Theme.STATUS_FG)
        screen.blit(rt, (win_w - rt.get_width() - 8, ty))


# ── Debug Panel ───────────────────────────────────────────────────────


class DebugPanel:
    """Register / disassembly / memory view panel."""

    def __init__(self, ui_scale: int = 1):
        self.visible = False
        self.width = int(380 * max(1, ui_scale * 0.75))

    def draw(self, pygame_module, screen, font, mono_font,
             sys_emu: "MegapadSystem", x: int, y: int, w: int, h: int):
        """Draw the debug panel."""
        if not self.visible:
            return

        pygame_module.draw.rect(screen, Theme.DEBUG_BG, (x, y, w, h))
        pygame_module.draw.line(screen, Theme.MENU_SEP, (x, y), (x, y + h))

        cpu = sys_emu.cpu
        cy = y + 4
        line_h = mono_font.get_linesize()
        pad = x + 8

        # Section: Registers
        lbl = font.render("REGISTERS", True, Theme.DEBUG_LABEL)
        screen.blit(lbl, (pad, cy))
        cy += line_h + 2

        for i in range(16):
            if cy + line_h > y + h - 4:
                break
            val = cpu.regs[i]
            tag = ""
            if i == cpu.psel:
                tag = " <PC"
            if i == cpu.xsel:
                tag += " <X"
            if i == cpu.spsel:
                tag += " <SP"
            color = Theme.DEBUG_PC if i == cpu.psel else Theme.DEBUG_VALUE
            rt = mono_font.render(f"R{i:<2d}= {val:#018x}{tag}", True, color)
            screen.blit(rt, (pad, cy))
            cy += line_h

        cy += 4
        if cy + line_h * 4 > y + h:
            return

        # Section: Flags
        flags = f"Z={cpu.flag_z} C={cpu.flag_c} N={cpu.flag_n} V={cpu.flag_v}"
        flags2 = f"P={cpu.flag_p} G={cpu.flag_g} I={cpu.flag_i} S={cpu.flag_s}"
        ft = mono_font.render(flags, True, Theme.DEBUG_VALUE)
        screen.blit(ft, (pad, cy))
        cy += line_h
        ft2 = mono_font.render(flags2, True, Theme.DEBUG_VALUE)
        screen.blit(ft2, (pad, cy))
        cy += line_h

        # D, Q, Priv
        misc = f"D={cpu.d_reg:#04x}  Q={cpu.q_out}  Priv={cpu.priv_level}"
        mt = mono_font.render(misc, True, Theme.DEBUG_VALUE)
        screen.blit(mt, (pad, cy))
        cy += line_h + 6

        if cy + line_h * 8 > y + h:
            return

        # Section: Disassembly around PC
        lbl2 = font.render("DISASSEMBLY", True, Theme.DEBUG_LABEL)
        screen.blit(lbl2, (pad, cy))
        cy += line_h + 2

        try:
            from cli import disasm_one
            pc_val = cpu.pc
            addr = max(0, pc_val - 10)
            for _ in range(14):
                if cy + line_h > y + h - 4 or addr >= cpu.mem_size:
                    break
                try:
                    text_str, size = disasm_one(cpu.mem, addr, cpu.mem_size)
                except Exception:
                    text_str, size = "???", 1

                is_pc = (addr == pc_val)
                prefix = "\u25b6" if is_pc else " "
                color = Theme.DEBUG_PC if is_pc else Theme.DEBUG_HEX
                line = f"{prefix}{addr:06x}: {text_str}"
                dt = mono_font.render(line, True, color)
                screen.blit(dt, (pad, cy))
                cy += line_h
                addr += size
        except ImportError:
            pass

        cy += 6
        if cy + line_h * 4 > y + h:
            return

        # Section: Memory around SP
        lbl3 = font.render("STACK (top 8)", True, Theme.DEBUG_LABEL)
        screen.blit(lbl3, (pad, cy))
        cy += line_h + 2

        sp_val = cpu.sp if hasattr(cpu, 'sp') else 0
        for i in range(min(8, (y + h - cy) // line_h)):
            a = (sp_val + i * 8) % cpu.mem_size
            if a + 8 <= cpu.mem_size:
                val = int.from_bytes(cpu.mem[a:a+8], 'little')
            else:
                val = 0
            prefix = "\u25b6" if i == 0 else " "
            line = f"{prefix}{a:06x}: {val:#018x}"
            st = mono_font.render(line, True, Theme.DEBUG_ADDR)
            screen.blit(st, (pad, cy))
            cy += line_h


# ── Snapshot (save/load) ──────────────────────────────────────────────


def save_snapshot(sys_emu: "MegapadSystem", path: str):
    """Reject the incomplete legacy format before touching ``path``."""
    del path
    sys_emu._require_complete_snapshot_support()


def load_snapshot(sys_emu: "MegapadSystem", path: str) -> bool:
    """Reject legacy snapshots before reading the file or changing state."""
    del path
    try:
        sys_emu._require_complete_snapshot_support()
    except RuntimeError as error:
        print(f"[snapshot] Restore unavailable: {error}")
        return False
    raise RuntimeError("complete snapshot loader is not implemented")


# ── Main Display ──────────────────────────────────────────────────────


class FramebufferDisplay:
    """Full GUI display for the Megapad-64 emulator.

    Features:
      - Menu bar (File, Machine, View)
      - Tab bar (Terminal, Graphics)
      - Optional debug panel (registers, disassembly, stack)
      - Status bar (cycles, MIPS, FPS, core states)
      - Keyboard input -> UART
      - Fail-closed snapshot controls pending a complete timeline format
    """

    TAB_TERMINAL = 0
    TAB_GRAPHICS = 1

    def __init__(self, sys_emu: "MegapadSystem", scale: int = 2,
                 title: str = "Megapad-64",
                 on_close: Optional[callable] = None):
        self.sys = sys_emu
        self.scale = max(1, scale)
        self.title = title
        self.on_close = on_close  # called when window is closed
        self._thread: threading.Thread | None = None
        self._stop_event = threading.Event()
        self._started = threading.Event()
        self.fps = 30
        self.active_tab = self.TAB_TERMINAL
        self.term = VirtualTerminal(TERM_COLS, TERM_ROWS,
                                     uart_inject=self.sys.uart.inject_input)
        self.status = StatusBar()
        self.debug = DebugPanel(ui_scale=self.scale)
        self._paused = False
        self._last_cycles = 0
        self._last_time = 0.0
        self._pending_action: Optional[str] = None
        # Compute scaled chrome sizes
        self._ui_scale = max(1.0, self.scale * 0.6)
        self._menu_h = int(_BASE_MENU_HEIGHT * self._ui_scale)
        self._tab_h = int(_BASE_TAB_HEIGHT * self._ui_scale)
        self._status_h = int(_BASE_STATUS_HEIGHT * self._ui_scale)

    # -- public API -------------------------------------------------------

    def start(self):
        """Start the display thread.  Returns once the window is open."""
        self.sys.uart._tx_listeners.append(self.term.write)

        # Set UART geometry to display terminal dimensions
        if hasattr(self.sys, 'uart_geom'):
            self.sys.uart_geom.host_set_size(self.term.cols, self.term.rows)

        self._stop_event.clear()
        self._started.clear()
        self._thread = threading.Thread(target=self._run, daemon=True,
                                        name="mp64-display")
        self._thread.start()
        self._started.wait(timeout=5.0)

    def stop(self):
        """Signal the display thread to shut down and wait for it."""
        self._stop_event.set()
        if self._thread is not None:
            self._thread.join(timeout=3.0)
            self._thread = None
        try:
            self.sys.uart._tx_listeners.remove(self.term.write)
        except ValueError:
            pass

    @property
    def running(self) -> bool:
        return self._thread is not None and self._thread.is_alive()

    @property
    def paused(self) -> bool:
        return self._paused

    # -- Menu callbacks ---------------------------------------------------

    def _cb_save_snapshot(self):
        self._pending_action = "save_snapshot"

    def _cb_load_snapshot(self):
        self._pending_action = "load_snapshot"

    def _cb_quit(self):
        self._stop_event.set()

    def _cb_reset(self):
        self.sys.boot()
        self.status.set_message("System reset")

    def _cb_pause(self):
        self._paused = not self._paused
        self.status.set_message("Paused" if self._paused else "Resumed")

    def _cb_toggle_debug(self):
        self.debug.visible = not self.debug.visible

    def _cb_tab_terminal(self):
        self.active_tab = self.TAB_TERMINAL

    def _cb_tab_graphics(self):
        self.active_tab = self.TAB_GRAPHICS

    # -- Disk callbacks ---------------------------------------------------

    def _cb_disk_swap(self):
        self._pending_action = "disk_swap"

    def _cb_disk_browse(self):
        self._pending_action = "disk_browse"

    def _cb_disk_extract_all(self):
        self._pending_action = "disk_extract_all"

    def _cb_disk_info(self):
        self._pending_action = "disk_info"

    def _cb_disk_save(self):
        self.sys.storage.save_image()
        self.status.set_message("Disk image saved")

    # -- internals --------------------------------------------------------

    def _service_uart_geom_resize_request(
        self,
        apply_resize,
    ) -> tuple[int, int, bool] | None:
        """Apply and conditionally acknowledge one firmware resize request."""
        geometry = getattr(self.sys, "uart_geom", None)
        if geometry is None:
            return None
        request = geometry.snapshot_resize_request()
        if request is None:
            return None
        generation, cols, rows = request
        accepted = 20 <= cols <= 400 and 5 <= rows <= 200
        schedule_response = getattr(
            self.sys,
            "schedule_terminal_resize_response",
            None,
        )
        if accepted:
            # A failing host operation leaves REQ_RESIZE set for retry.
            apply_resize(cols, rows)
            if schedule_response is not None:
                current_request = geometry.snapshot_resize_request()
                completed = (
                    current_request is not None
                    and current_request[0] == generation
                )
                schedule_response(
                    generation,
                    accepted=True,
                    cols=cols,
                    rows=rows,
                )
            else:
                completed = geometry.host_accept_resize_if_pending(
                    generation, cols, rows)
        else:
            if schedule_response is not None:
                current_request = geometry.snapshot_resize_request()
                completed = (
                    current_request is not None
                    and current_request[0] == generation
                )
                schedule_response(
                    generation,
                    accepted=False,
                )
            else:
                completed = geometry.host_deny_resize_if_pending(generation)
        if not completed:
            # Firmware changed/cancelled the request while the host operation
            # ran.  A successful host resize is irreversible here, so publish
            # its actual size without clearing any newer pending request.
            if accepted:
                geometry.host_set_size(cols, rows)
            return None
        return cols, rows, accepted

    def _service_uart_geom_resize_request_safely(
        self,
        apply_resize,
        resize_error,
    ) -> tuple[int, int, bool] | None:
        """Keep the display alive when its backend rejects a resize."""
        try:
            return self._service_uart_geom_resize_request(apply_resize)
        except resize_error as exc:
            self.status.set_message(f"Resize failed: {exc}")
            return None

    def _apply_uart_geom_resize(
        self,
        pygame,
        menubar,
        ui_font,
        cell_w: int,
        cell_h: int,
        chrome_h: int,
        cols: int,
        rows: int,
    ):
        """Apply host display state only after set_mode accepts the size."""
        new_term_w = cols * cell_w
        new_term_h = rows * cell_h
        debug_w = self.debug.width if self.debug.visible else 0
        new_win_w = new_term_w + debug_w
        new_win_h = new_term_h + chrome_h
        new_screen = pygame.display.set_mode(
            (new_win_w, new_win_h), pygame.RESIZABLE)
        self.term.resize(cols, rows)
        menubar.layout(pygame, ui_font, new_win_w)
        return new_screen, new_term_w, new_win_w, new_win_h

    def _build_menus(self) -> MenuBar:
        return MenuBar([
            Menu("File", [
                MenuItem("Save Snapshot...", self._cb_save_snapshot, "Ctrl+S"),
                MenuItem("Load Snapshot...", self._cb_load_snapshot, "Ctrl+O"),
                MenuItem("", separator=True),
                MenuItem("Quit", self._cb_quit, "Ctrl+Q"),
            ]),
            Menu("Machine", [
                MenuItem("Reset", self._cb_reset, "Ctrl+R"),
                MenuItem("Pause / Resume", self._cb_pause, "F5"),
                MenuItem("", separator=True),
                MenuItem("Step (1 instruction)", lambda: None, "F10"),
            ]),
            Menu("View", [
                MenuItem("Terminal", self._cb_tab_terminal, "F1"),
                MenuItem("Graphics", self._cb_tab_graphics, "F2"),
                MenuItem("", separator=True),
                MenuItem("Debug Panel", self._cb_toggle_debug, "F3"),
            ]),
            Menu("Disk", [
                MenuItem("Swap Image...", self._cb_disk_swap, "Ctrl+D"),
                MenuItem("Browse / Extract...", self._cb_disk_browse, "Ctrl+E"),
                MenuItem("Extract All...", self._cb_disk_extract_all),
                MenuItem("", separator=True),
                MenuItem("Disk Info", self._cb_disk_info),
                MenuItem("Save Image", self._cb_disk_save),
            ]),
        ])

    def _run(self):
        """Main display loop (runs in background thread)."""
        import pygame

        fb = self.sys.fb
        pygame.init()
        pygame.key.set_repeat(400, 35)  # 400ms delay, then repeat every 35ms
        pygame.display.set_caption(self.title)

        # Fonts — scale UI text with the display scale
        term_font_size = max(12, 14 * self.scale)
        term_font = pygame.font.SysFont("monospace", term_font_size)
        test = term_font.render("M", True, (255, 255, 255))
        cell_w = test.get_width()
        cell_h = term_font.get_linesize()

        ui_font_size = max(12, int(13 * self._ui_scale))
        ui_font = pygame.font.SysFont("sans", ui_font_size)
        mono_font_size = max(11, int(12 * self._ui_scale))
        mono_font = pygame.font.SysFont("monospace", mono_font_size)

        menu_h = self._menu_h
        tab_h = self._tab_h
        status_h = self._status_h

        # Window dimensions
        term_pixel_w = self.term.cols * cell_w
        term_pixel_h = self.term.rows * cell_h
        chrome_h = menu_h + tab_h + status_h
        content_w = term_pixel_w
        win_w = content_w + (self.debug.width if self.debug.visible else 0)
        win_h = term_pixel_h + chrome_h

        screen = pygame.display.set_mode((win_w, win_h), pygame.RESIZABLE)
        clock = pygame.time.Clock()

        # Build menus
        menubar = self._build_menus()
        menubar.layout(pygame, ui_font, win_w)

        def apply_uart_resize(cols: int, rows: int):
            nonlocal content_w, screen, win_w, win_h
            (
                screen,
                content_w,
                win_w,
                win_h,
            ) = self._apply_uart_geom_resize(
                pygame,
                menubar,
                ui_font,
                cell_w,
                cell_h,
                chrome_h,
                cols,
                rows,
            )

        # Framebuffer surface
        fb_surface = pygame.Surface((320, 240))
        last_w, last_h, last_mode = 0, 0, -1

        # Glyph cache
        glyph_cache: dict = {}
        term_surf_cached = None
        last_cursor_blink = True

        # Cursor blink
        cursor_blink = True
        last_blink = pygame.time.get_ticks()

        # MIPS tracking
        self._last_cycles = self.sys.cpu.cycle_count
        self._last_time = time.time()

        self._started.set()

        try:
            while not self._stop_event.is_set():
                # ── Handle pending cross-thread actions ───────
                if self._pending_action == "save_snapshot":
                    self._pending_action = None
                    path = SimpleDialog.file_save(pygame, screen, ui_font,
                                                   "snapshot.mp64")
                    if path:
                        try:
                            save_snapshot(self.sys, path)
                            self.status.set_message(f"Saved: {path}")
                        except Exception as e:
                            self.status.set_message(f"Save failed: {e}")

                elif self._pending_action == "load_snapshot":
                    self._pending_action = None
                    path = SimpleDialog.file_open(pygame, screen, ui_font,
                                                    "snapshot.mp64")
                    if path and os.path.exists(path):
                        ok = load_snapshot(self.sys, path)
                        if ok:
                            self.status.set_message(f"Loaded: {path}")
                        else:
                            self.status.set_message(f"Load failed: {path}")
                    elif path:
                        self.status.set_message(f"File not found: {path}")

                elif self._pending_action == "disk_swap":
                    self._pending_action = None
                    cur = self.sys.storage.image_path or ""
                    new_path = SimpleDialog.disk_swap(
                        pygame, screen, ui_font, cur)
                    if new_path:
                        try:
                            old = self.sys.storage.image_path or "(none)"
                            self.sys.storage.swap_image(new_path)
                            self.sys.sysinfo.has_storage = True
                            self.status.set_message(
                                f"Swapped: {old} \u2192 {new_path}")
                        except Exception as e:
                            self.status.set_message(f"Swap failed: {e}")

                elif self._pending_action == "disk_browse":
                    self._pending_action = None
                    if not self.sys.storage._image_data:
                        self.status.set_message("No disk image attached")
                    else:
                        try:
                            fs = MP64FS(bytearray(self.sys.storage._image_data))
                        except ValueError as exc:
                            self.status.set_message(f"Invalid filesystem: {exc}")
                            continue
                        chosen = SimpleDialog.disk_browser(
                            pygame, screen, ui_font, fs)
                        if chosen:
                            dest_str = SimpleDialog.pick_directory(
                                pygame, screen, ui_font,
                                default="extracted",
                                title="Extract Selected Files To")
                            if dest_str is None:
                                continue
                            dest = Path(dest_str)
                            dest.mkdir(parents=True, exist_ok=True)
                            count = 0
                            for name in chosen:
                                try:
                                    data = fs.read_file(name)
                                    data = data.rstrip(b"\x00")
                                    (dest / name).write_bytes(data)
                                    count += 1
                                except Exception:
                                    pass
                            self.status.set_message(
                                f"Extracted {count} file(s) \u2192 {dest}/")

                elif self._pending_action == "disk_extract_all":
                    self._pending_action = None
                    if not self.sys.storage._image_data:
                        self.status.set_message("No disk image attached")
                    else:
                        try:
                            fs = MP64FS(bytearray(self.sys.storage._image_data))
                        except ValueError as exc:
                            self.status.set_message(f"Invalid filesystem: {exc}")
                            continue
                        dest_str = SimpleDialog.pick_directory(
                            pygame, screen, ui_font,
                            default="extracted",
                            title="Extract All Files To")
                        if dest_str is None:
                            continue
                        dest = Path(dest_str)
                        dest.mkdir(parents=True, exist_ok=True)
                        count = 0
                        for e in fs.list_files():
                            if e.ftype in (FTYPE_FREE, FTYPE_DIR):
                                continue
                            try:
                                data = fs.read_file(e.name, parent=e.parent)
                                data = data.rstrip(b"\x00")
                                (dest / e.name).write_bytes(data)
                                count += 1
                            except Exception:
                                pass
                        self.status.set_message(
                            f"Extracted all ({count} files) \u2192 {dest}/")

                elif self._pending_action == "disk_info":
                    self._pending_action = None
                    s = self.sys.storage
                    if not s._image_data:
                        self.status.set_message("No disk image attached")
                    else:
                        try:
                            fs = MP64FS(bytearray(s._image_data))
                        except ValueError as exc:
                            self.status.set_message(f"Invalid filesystem: {exc}")
                            continue
                        meta = fs.info()
                        if meta.get("formatted"):
                            self.status.set_message(
                                f"Disk: {s.image_path}  "
                                f"{meta['files']} files  "
                                f"{meta['free_sectors']} free sectors")
                        else:
                            self.status.set_message(
                                f"Disk: {s.image_path}  "
                                f"({s.total_sectors} sectors, unformatted)")

                # ── Handle pygame events ──────────────────────
                for event in pygame.event.get():
                    if event.type == pygame.QUIT:
                        self._stop_event.set()
                        return
                    elif event.type == pygame.VIDEORESIZE:
                        win_w, win_h = event.w, event.h
                        screen = pygame.display.set_mode((win_w, win_h),
                                                          pygame.RESIZABLE)
                        menubar.layout(pygame, ui_font, win_w)
                        # Recompute terminal grid dimensions from new window size
                        avail_w = win_w - (self.debug.width if self.debug.visible else 0)
                        avail_h = win_h - chrome_h
                        new_cols = max(20, avail_w // cell_w)
                        new_rows = max(5, avail_h // cell_h)
                        if new_cols != self.term.cols or new_rows != self.term.rows:
                            self.term.resize(new_cols, new_rows)
                            if hasattr(self.sys, 'uart_geom'):
                                self.sys.uart_geom.host_set_size(
                                    new_cols, new_rows)
                    elif event.type == pygame.KEYDOWN:
                        mods = pygame.key.get_mods()
                        ctrl = mods & pygame.KMOD_CTRL

                        if ctrl and event.key == pygame.K_q:
                            self._stop_event.set()
                            return
                        elif ctrl and event.key == pygame.K_s:
                            self._cb_save_snapshot()
                        elif ctrl and event.key == pygame.K_o:
                            self._cb_load_snapshot()
                        elif ctrl and event.key == pygame.K_d:
                            self._cb_disk_swap()
                        elif ctrl and event.key == pygame.K_e:
                            self._cb_disk_browse()
                        elif ctrl and event.key == pygame.K_r:
                            self._cb_reset()
                        elif event.key == pygame.K_F1:
                            self.active_tab = self.TAB_TERMINAL
                            menubar.active_menu = -1
                        elif event.key == pygame.K_F2:
                            self.active_tab = self.TAB_GRAPHICS
                            menubar.active_menu = -1
                        elif event.key == pygame.K_F3:
                            self._cb_toggle_debug()
                            debug_w = self.debug.width if self.debug.visible else 0
                            new_w = content_w + debug_w
                            win_w = new_w
                            screen = pygame.display.set_mode(
                                (win_w, win_h), pygame.RESIZABLE)
                            menubar.layout(pygame, ui_font, win_w)
                        elif event.key == pygame.K_F5:
                            self._cb_pause()
                        elif event.key == pygame.K_F10:
                            try:
                                self.sys.step()
                                self.status.set_message("Stepped 1 instruction")
                            except Exception:
                                pass
                        elif not menubar.is_open():
                            # Forward keys to UART
                            if event.unicode and ord(event.unicode) < 128:
                                ch = event.unicode.encode('ascii', 'ignore')
                                if ch:
                                    self.sys.uart.inject_input(ch)
                            elif event.key == pygame.K_RETURN:
                                self.sys.uart.inject_input(b'\r')
                            elif event.key == pygame.K_BACKSPACE:
                                self.sys.uart.inject_input(b'\x08')
                            elif event.key == pygame.K_UP:
                                self.sys.uart.inject_input(b'\x1b[A')
                            elif event.key == pygame.K_DOWN:
                                self.sys.uart.inject_input(b'\x1b[B')
                            elif event.key == pygame.K_RIGHT:
                                self.sys.uart.inject_input(b'\x1b[C')
                            elif event.key == pygame.K_LEFT:
                                self.sys.uart.inject_input(b'\x1b[D')
                            elif event.key == pygame.K_TAB:
                                self.sys.uart.inject_input(b'\x09')
                            elif event.key == pygame.K_DELETE:
                                self.sys.uart.inject_input(b'\x7f')
                            elif event.key == pygame.K_HOME:
                                self.sys.uart.inject_input(b'\x1b[H')
                            elif event.key == pygame.K_END:
                                self.sys.uart.inject_input(b'\x1b[F')
                            elif event.key == pygame.K_PAGEUP:
                                self.sys.uart.inject_input(b'\x1b[5~')
                            elif event.key == pygame.K_PAGEDOWN:
                                self.sys.uart.inject_input(b'\x1b[6~')

                    elif event.type == pygame.MOUSEBUTTONDOWN:
                        mx, my = event.pos
                        if my < menu_h or menubar.is_open():
                            cb = menubar.handle_click(mx, my, font=ui_font)
                            if cb:
                                cb()
                        elif menu_h <= my < menu_h + tab_h:
                            debug_w = self.debug.width if self.debug.visible else 0
                            tab_w = (win_w - debug_w) // 2
                            if mx < tab_w:
                                self.active_tab = self.TAB_TERMINAL
                            elif mx < tab_w * 2:
                                self.active_tab = self.TAB_GRAPHICS

                # ── Handle firmware resize requests ───────────
                resize_request = (
                    self._service_uart_geom_resize_request_safely(
                        apply_uart_resize, pygame.error)
                )
                if resize_request is not None:
                    rc, rr, accepted = resize_request
                    if accepted:
                        self.status.set_message(
                            f"Resize accepted: {rc}x{rr}")
                    else:
                        self.status.set_message(
                            f"Resize denied: {rc}x{rr} out of range")

                # ── Update status metrics ─────────────────────
                now = time.time()
                if now - self._last_time >= 1.0:
                    current_cycles = self.sys.cpu.cycle_count
                    delta = current_cycles - self._last_cycles
                    elapsed = now - self._last_time
                    self.status.mips = (delta / elapsed) / 1e6 if elapsed > 0 else 0
                    self._last_cycles = current_cycles
                    self._last_time = now

                self.status.cycles = self.sys.cpu.cycle_count
                self.status.fps = clock.get_fps()
                self.status.paused = self._paused

                # Core states
                states = []
                for core in self.sys.cores[:4]:
                    if core.halted:
                        states.append("halt")
                    elif core.idle:
                        states.append("idle")
                    else:
                        states.append("run")
                self.status.core_states = states

                # Cursor blink
                tick_now = pygame.time.get_ticks()
                if tick_now - last_blink >= CURSOR_BLINK_MS:
                    cursor_blink = not cursor_blink
                    last_blink = tick_now

                # ── Render ────────────────────────────────────
                screen.fill(Theme.BG)

                debug_w = self.debug.width if self.debug.visible else 0
                content_area_w = win_w - debug_w
                tab_y = menu_h
                content_y = menu_h + tab_h
                content_h = win_h - chrome_h

                # ── Tab bar ───────────────────────────────────
                self._draw_tabs(pygame, screen, ui_font,
                                content_area_w, tab_h, tab_y)

                # ── Content area ──────────────────────────────
                content_rect = pygame.Rect(0, content_y,
                                           content_area_w, content_h)

                if self.active_tab == self.TAB_TERMINAL:
                    need_render = (self.term._dirty
                                   or cursor_blink != last_cursor_blink
                                   or term_surf_cached is None)
                    if need_render:
                        term_surf_cached = self.term.render(
                            pygame, term_font, cell_w, cell_h,
                            show_cursor=cursor_blink,
                            _cache=glyph_cache)
                        last_cursor_blink = cursor_blink
                    term_surf = term_surf_cached
                    tx = (content_rect.width - term_surf.get_width()) // 2
                    ty = (content_rect.height - term_surf.get_height()) // 2
                    screen.blit(term_surf,
                                (content_rect.x + max(0, tx),
                                 content_rect.y + max(0, ty)))

                elif self.active_tab == self.TAB_GRAPHICS:
                    fb_enable, w, h, mode = _framebuffer_display_config(fb)
                    if not (fb_enable & 1):
                        label = ui_font.render(
                            "Framebuffer disabled  \u2014  use GFX-INIT",
                            True, (100, 100, 120))
                        screen.blit(label,
                                    (content_rect.x + 10,
                                     content_rect.y + 10))
                    else:
                        if w >= 1 and h >= 1:
                            if (w != last_w or h != last_h
                                    or mode != last_mode):
                                last_w, last_h, last_mode = w, h, mode
                                fb_surface = pygame.Surface((w, h))

                            self._render_fb(fb, fb_surface, w, h, mode)

                            sw = content_rect.width
                            sh = content_rect.height
                            aspect = w / h
                            if sw / sh > aspect:
                                sh2 = sh
                                sw2 = int(sh2 * aspect)
                            else:
                                sw2 = sw
                                sh2 = int(sw2 / aspect)
                            scaled = pygame.transform.scale(
                                fb_surface, (sw2, sh2))
                            ox = (content_rect.width - sw2) // 2
                            oy = (content_rect.height - sh2) // 2
                            screen.blit(scaled,
                                        (content_rect.x + ox,
                                         content_rect.y + oy))

                            _framebuffer_host_present(fb)

                # ── Debug panel ───────────────────────────────
                if self.debug.visible:
                    self.debug.draw(pygame, screen, ui_font, mono_font,
                                    self.sys,
                                    content_area_w, content_y,
                                    debug_w, content_h)

                # ── Menu bar (drawn last, on top) ─────────────
                menubar.draw(pygame, screen, ui_font, win_w, menu_h)

                # ── Status bar ────────────────────────────────
                self.status.draw(pygame, screen, ui_font, win_w, win_h,
                                 status_h)

                pygame.display.flip()
                clock.tick(self.fps)

        except Exception as e:
            import traceback
            print(f"\n[display] error: {e}")
            traceback.print_exc()
        finally:
            pygame.quit()
            # Fire the on_close callback (e.g. to exit the CLI process)
            if self.on_close:
                self.on_close()

    def _draw_tabs(self, pygame, screen, font, area_w: int,
                    tab_h: int, y: int):
        """Draw the tab bar."""
        tab_w = area_w // 2
        tabs = [
            ("Terminal [F1]", self.TAB_TERMINAL),
            ("Graphics [F2]", self.TAB_GRAPHICS),
        ]
        for i, (label, tab_id) in enumerate(tabs):
            x = i * tab_w
            active = (self.active_tab == tab_id)
            bg = Theme.TAB_ACTIVE if active else Theme.TAB_BG
            fg = Theme.TAB_ACTIVE_FG if active else Theme.TAB_FG
            pygame.draw.rect(screen, bg, (x, y, tab_w, tab_h))
            if active:
                pygame.draw.rect(screen, Theme.TAB_ACCENT,
                                 (x, y + tab_h - 2, tab_w, 2))
            text = font.render(label, True, fg)
            tx = x + (tab_w - text.get_width()) // 2
            ty_off = (tab_h - text.get_height()) // 2
            screen.blit(text, (tx, y + ty_off))
        pygame.draw.line(screen, (60, 60, 75),
                         (tab_w, y), (tab_w, y + tab_h - 1))

    def _resolve_fb_mem(self, base_addr: int):
        """Return (buffer, offset) for framebuffer base address."""
        # Check VRAM first (dedicated graphics memory)
        if self.sys.vram_size > 0:
            vram_base = self.sys.vram_base
            vram_end = self.sys.vram_end
            if vram_base <= base_addr < vram_end:
                return self.sys._vram_mem, base_addr - vram_base
        if self.sys.ext_mem_size > 0:
            ext_base = self.sys.ext_mem_base
            ext_end = self.sys.ext_mem_end
            if ext_base <= base_addr < ext_end:
                return self.sys._ext_mem, base_addr - ext_base
        if base_addr >= HBW_BASE:
            off = base_addr - HBW_BASE
            if off < len(self.sys._hbw_mem):
                return self.sys._hbw_mem, off
        return None, 0

    def _render_fb(self, fb, surface, w: int, h: int, mode: int):
        """Read pixel data and paint onto a pygame Surface."""
        import pygame
        import numpy as np

        # Fast path: C++ pixel conversion (no GIL, no per-pixel Python)
        if hasattr(fb, '_cs') and hasattr(fb._cs, 'render_fb_rgb'):
            try:
                result = fb._cs.render_fb_rgb()
            except RuntimeError as exc:
                if str(exc) == _FRAMEBUFFER_RENDER_BUSY:
                    return
                raise
            if result is not None:
                pixels_rgb = np.asarray(result)
                if pixels_rgb.shape == (w, h, 3):
                    pygame.surfarray.blit_array(surface, pixels_rgb)
            # A native-capable framebuffer owns its complete scanout path.
            # None and shape mismatches mean that this frame is stale,
            # unmapped, or outside the native renderer's safety limits.  Do
            # not bypass its memory guard and bounds checks by falling through
            # to the raw Python renderer.
            return

        base_addr = fb.fb_base
        stride = fb.stride
        mem, mem_off = self._resolve_fb_mem(base_addr)
        if mem is None:
            return

        if mode == 0:
            # 8-bit indexed color
            pal = fb.palette
            pal_lut = np.zeros((256, 3), dtype=np.uint8)
            for i in range(256):
                rgb = pal[i]
                pal_lut[i, 0] = (rgb >> 16) & 0xFF
                pal_lut[i, 1] = (rgb >> 8) & 0xFF
                pal_lut[i, 2] = rgb & 0xFF
            pixels_rgb = np.zeros((w, h, 3), dtype=np.uint8)
            for y_row in range(h):
                row_off = mem_off + y_row * stride
                end = row_off + w
                if end > len(mem):
                    break
                row = np.frombuffer(mem, dtype=np.uint8,
                                    count=w, offset=row_off)
                pixels_rgb[:, y_row, :] = pal_lut[row]
            pygame.surfarray.blit_array(surface, pixels_rgb)

        elif mode == 1:
            # RGB565
            pixels_rgb = np.zeros((w, h, 3), dtype=np.uint8)
            for y_row in range(h):
                row_off = mem_off + y_row * stride
                end = row_off + w * 2
                if end > len(mem):
                    break
                raw = np.frombuffer(mem, dtype=np.uint16,
                                    count=w, offset=row_off)
                pixels_rgb[:, y_row, 0] = ((raw >> 11) & 0x1F).astype(np.uint8) << 3
                pixels_rgb[:, y_row, 1] = ((raw >> 5) & 0x3F).astype(np.uint8) << 2
                pixels_rgb[:, y_row, 2] = (raw & 0x1F).astype(np.uint8) << 3
            pygame.surfarray.blit_array(surface, pixels_rgb)

        elif mode == 3:
            # RGBA8888
            pixels_rgb = np.zeros((w, h, 3), dtype=np.uint8)
            for y_row in range(h):
                row_off = mem_off + y_row * stride
                end = row_off + w * 4
                if end > len(mem):
                    break
                raw = np.frombuffer(mem, dtype=np.uint8,
                                    count=w * 4, offset=row_off).reshape(w, 4)
                pixels_rgb[:, y_row, 0] = raw[:, 0]
                pixels_rgb[:, y_row, 1] = raw[:, 1]
                pixels_rgb[:, y_row, 2] = raw[:, 2]
            pygame.surfarray.blit_array(surface, pixels_rgb)

        else:
            surface.fill((64, 64, 64))


# ── Headless Display (testing) ──────────────────────────────────────


class HeadlessDisplay:
    """No-op display for testing — records framebuffer snapshots."""

    def __init__(self, sys_emu: "MegapadSystem"):
        self.sys = sys_emu
        self.snapshots: list[bytes] = []

    def start(self):
        pass

    def stop(self):
        pass

    def _resolve_fb_mem(self, base_addr: int):
        # Check VRAM first (dedicated graphics memory)
        if self.sys.vram_size > 0:
            vram_base = self.sys.vram_base
            vram_end = self.sys.vram_end
            if vram_base <= base_addr < vram_end:
                return self.sys._vram_mem, base_addr - vram_base
        if self.sys.ext_mem_size > 0:
            ext_base = self.sys.ext_mem_base
            ext_end = self.sys.ext_mem_end
            if ext_base <= base_addr < ext_end:
                return self.sys._ext_mem, base_addr - ext_base
        if base_addr >= HBW_BASE:
            off = base_addr - HBW_BASE
            if off < len(self.sys._hbw_mem):
                return self.sys._hbw_mem, off
        return None, 0

    def snapshot(self) -> bytes | None:
        fb = self.sys.fb
        (
            base_addr,
            _width,
            h,
            stride,
            _mode,
            enable,
            _vsync_count,
            _vblank,
            _cycles_per_frame,
        ) = fb.snapshot()
        if not (enable & 1):
            return None
        mem, mem_off = self._resolve_fb_mem(base_addr)
        if mem is None:
            return None
        end = mem_off + stride * h
        if end > len(mem):
            return None
        data = bytes(mem[mem_off:end])
        self.snapshots.append(data)
        return data

    @property
    def running(self) -> bool:
        return False
