# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused keyboard-forwarding contracts for the shared pygame viewer."""

from __future__ import annotations

import base64
import json
import os
import shutil
import subprocess
import sys
from contextlib import nullcontext
from dataclasses import replace
from pathlib import Path
from types import SimpleNamespace

import pytest

import session_viewer
from display import ATTR_CONTINUATION, ATTR_WIDE, VirtualTerminal
from rich_terminal.appearance import APPEARANCE_NAMES, get_appearance
from rich_terminal.retained_model import ResourceFormat
from rich_terminal.retained_scene import ImageFit, ObjectBounds
from rich_terminal.retained_view import (
    DisplayScope,
    ImageDraw,
    ImageResourceManifest,
    RetainedDrawPlane,
    RetainedRegionDraw,
)
from shared.session import (
    TerminalCell,
    TerminalDisplayOffer,
    TerminalSnapshot,
)
from session_viewer import (
    CellSelection,
    HostClipboard,
    CLIPBOARD_TEXT_TYPE,
    cell_at,
    panel_columns,
    paste_text,
    selection_text,
    word_at,
    DISPLAY_CLAIM_RETRY_SECONDS,
    KEY_REPEAT_DELAY_MS,
    KEY_REPEAT_INTERVAL_MS,
    _DisplayResourceCache,
    _GuestKeyboardForwarder,
    _RetainedDisplayState,
    _accept_screen_update,
    _accept_status_update,
    _accepted_presentation_revision,
    _configure_keyboard,
    _pygame_guest_key,
    _RedrawGate,
    _retry_display_claim,
    _status_line,
    compose_terminal_frame,
    draw_flip_and_present,
)
from shared_session import (
    display_offer_to_wire,
    display_scope_to_wire,
    snapshot_to_wire,
)


class _FakeKeyModule:
    def __init__(self):
        self.calls = []

    def start_text_input(self):
        self.calls.append(("start_text_input",))

    def set_repeat(self, delay, interval):
        self.calls.append(("set_repeat", delay, interval))

    def get_mods(self):
        return 0


class _FakePygame:
    KMOD_SHIFT = 0x01
    KMOD_ALT = 0x02
    KMOD_CTRL = 0x04
    KMOD_MODE = 0x08

    K_a = 100
    K_z = 125
    K_0 = 200
    K_9 = 209
    K_SPACE = 300

    K_RETURN = 400
    K_ESCAPE = 401
    K_TAB = 402
    K_BACKSPACE = 403
    K_DELETE = 404
    K_UP = 405
    K_DOWN = 406
    K_LEFT = 407
    K_RIGHT = 408
    K_HOME = 409
    K_END = 410
    K_PAGEUP = 411
    K_PAGEDOWN = 412
    K_INSERT = 413
    K_F1 = 414
    K_F2 = 415
    K_F3 = 416
    K_F4 = 417
    K_F5 = 418
    K_F6 = 419
    K_F7 = 420
    K_F8 = 421
    K_F9 = 422
    K_F10 = 423
    K_F11 = 424
    K_F12 = 425

    def __init__(self):
        self.key = _FakeKeyModule()


class _RecordingClient:
    def __init__(self, responses=None):
        self.requests = []
        self.responses = list(responses or [])

    def request(self, method, **params):
        self.requests.append((method, params))
        if self.responses:
            response = self.responses.pop(0)
            if isinstance(response, dict):
                return response
            return {"status": response}
        return {"status": "progress"}


def _key_event(key, *, mod=0, unicode=""):
    return SimpleNamespace(key=key, mod=mod, unicode=unicode)


def _display_offer(offer_id=1, *, char="X"):
    scope = DisplayScope(1, 2, 0, offer_id, 0, offer_id, offer_id)
    snapshot = TerminalSnapshot(
        cols=1,
        rows=1,
        cells=((TerminalCell(char, (1, 2, 3), (4, 5, 6), 0),),),
        cursor_col=0,
        cursor_row=0,
        cursor_visible=True,
        alternate_screen=False,
    )
    plane = RetainedDrawPlane(
        retained_initialized=True,
        retained_visible=bool(offer_id & 1),
        regions=(),
    )
    return TerminalDisplayOffer(offer_id, scope, snapshot, plane)


def _image_offer(
    data: bytes,
    *,
    offer_id: int = 1,
    resource_id: int = 9,
    opacity: int = 0xFF,
) -> TerminalDisplayOffer:
    if len(data) != 8:
        raise ValueError("test RGBA image must contain exactly two pixels")
    manifest = ImageResourceManifest(
        owner_id=3,
        owner_generation=4,
        resource_id=resource_id,
        format=ResourceFormat.RGBA8,
        width=2,
        height=1,
        byte_length=len(data),
    )
    draw = ImageDraw(
        object_id=5,
        z_order=0,
        bounds=ObjectBounds(0, 0, 1, 1),
        resource_id=resource_id,
        fit=ImageFit.STRETCH,
        opacity=opacity,
    )
    region = RetainedRegionDraw(
        owner_id=manifest.owner_id,
        owner_generation=manifest.owner_generation,
        region_id=6,
        logical_x=0,
        logical_y=0,
        logical_cols=1,
        logical_rows=1,
        clip_x=0,
        clip_y=0,
        clip_cols=1,
        clip_rows=1,
        z_order=0,
        clipped=True,
        draws=(draw,),
    )
    scope = DisplayScope(1, 2, 0, offer_id, 0, offer_id, offer_id)
    return TerminalDisplayOffer(
        offer_id,
        scope,
        _display_offer(1).cell,
        RetainedDrawPlane(True, True, (region,), (), (manifest,)),
    )


def _resource_chunk_response(
    offer: TerminalDisplayOffer,
    data: bytes,
    *,
    offset: int,
    chunk: bytes,
) -> dict:
    manifest = offer.retained.resources[0]
    next_offset = offset + len(chunk)
    return {
        "status": "chunk",
        "available": True,
        "owner_id": manifest.owner_id,
        "owner_generation": manifest.owner_generation,
        "resource_id": manifest.resource_id,
        "offset": offset,
        "next_offset": next_offset,
        "byte_length": len(data),
        "data_base64": base64.b64encode(chunk).decode("ascii"),
        "eof": next_offset == len(data),
    }


def test_keyboard_configuration_enables_established_repeat_rate():
    pygame = _FakePygame()

    _configure_keyboard(pygame)

    assert pygame.key.calls == [
        ("start_text_input",),
        ("set_repeat", KEY_REPEAT_DELAY_MS, KEY_REPEAT_INTERVAL_MS),
    ]
    assert (KEY_REPEAT_DELAY_MS, KEY_REPEAT_INTERVAL_MS) == (400, 35)


def test_alt_digit_is_forwarded_once_without_textinput_leak():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    event = _key_event(pygame.K_0 + 5, mod=pygame.KMOD_ALT, unicode="5")

    assert keyboard.key_down(event)
    assert keyboard.text_input(SimpleNamespace(text="5"))
    keyboard.key_up(event)

    assert client.requests == [
        ("send_key", {"key": "alt+5", "generation": 0})
    ]


def test_modified_chord_does_not_suppress_unrelated_composed_text():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    event = _key_event(pygame.K_a + 5, mod=pygame.KMOD_ALT, unicode="f")

    assert keyboard.key_down(event)
    assert keyboard.text_input(SimpleNamespace(text="é"))
    assert keyboard.text_input(SimpleNamespace(text="f"))

    assert client.requests == [
        ("send_key", {"key": "alt+f", "generation": 0}),
        ("send_text", {"text": "é", "generation": 0}),
    ]


def test_named_keydown_repeats_and_modified_navigation_is_preserved():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    backspace = _key_event(pygame.K_BACKSPACE)
    alt_left = _key_event(pygame.K_LEFT, mod=pygame.KMOD_ALT)

    assert keyboard.key_down(backspace)
    assert keyboard.key_down(backspace, repeated=True)
    assert _pygame_guest_key(pygame, alt_left) == "alt+left"
    assert keyboard.key_down(alt_left)

    assert client.requests == [
        ("send_key", {"key": "backspace", "generation": 0}),
        ("send_key", {"key": "backspace", "generation": 0}),
        ("send_key", {"key": "alt+left", "generation": 0}),
    ]


def test_activation_keys_and_shortcuts_do_not_repeat():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    enter = _key_event(pygame.K_RETURN)
    alt_digit = _key_event(pygame.K_0 + 5, mod=pygame.KMOD_ALT, unicode="5")

    assert keyboard.key_down(enter)
    assert keyboard.key_down(enter, repeated=True)
    assert keyboard.key_down(alt_digit)
    assert keyboard.key_down(alt_digit, repeated=True)

    assert client.requests == [
        ("send_key", {"key": "enter", "generation": 0}),
        ("send_key", {"key": "alt+5", "generation": 0}),
    ]


def test_altgr_and_composed_text_remain_textinput_driven():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    altgr = _key_event(
        pygame.K_0 + 5,
        mod=pygame.KMOD_CTRL | pygame.KMOD_ALT | pygame.KMOD_MODE,
        unicode="€",
    )

    assert not keyboard.key_down(altgr)
    assert keyboard.text_input(SimpleNamespace(text="€"))

    assert client.requests == [
        ("send_text", {"text": "€", "generation": 0})
    ]


def test_focus_reset_releases_modified_text_suppression():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    event = _key_event(pygame.K_a + 5, mod=pygame.KMOD_ALT, unicode="f")

    assert keyboard.key_down(event)
    keyboard.reset()
    assert keyboard.text_input(SimpleNamespace(text="x"))

    assert client.requests == [
        ("send_key", {"key": "alt+f", "generation": 0}),
        ("send_text", {"text": "x", "generation": 0}),
    ]


def test_backpressured_input_is_retained_and_retried_in_order():
    pygame = _FakePygame()
    client = _RecordingClient(
        responses=("backpressured", "progress", "progress")
    )
    keyboard = _GuestKeyboardForwarder(
        pygame,
        client,
        max_pending_events=2,
    )

    assert keyboard.key_down(_key_event(pygame.K_RETURN))
    assert keyboard.pending_events == 1
    assert keyboard.text_input(SimpleNamespace(text="x"))
    assert keyboard.pending_events == 2
    assert client.requests == [
        ("send_key", {"key": "enter", "generation": 0})
    ]

    keyboard.flush_pending()

    assert keyboard.pending_events == 0
    assert client.requests == [
        ("send_key", {"key": "enter", "generation": 0}),
        ("send_key", {"key": "enter", "generation": 0}),
        ("send_text", {"text": "x", "generation": 0}),
    ]


def _cells(*rows: str):
    width = max(map(len, rows))
    return [[(char, 7, 0, 0) for char in row.ljust(width)] for row in rows]


# A sheet as Desk draws one, framed in box drawing over other text: prose,
# then a link cut at the frame's inner width, whose last row is shorter,
# then more prose.  Columns 4 to 15 are inside the frame.
SHEET = _cells(
    "ab ┌─Sheet──────┐ cd",
    "ab │Open this:  │ cd",
    "ab │            │ cd",
    "ab │https://exam│ cd",
    "ab │ple.test/sig│ cd",
    "ab │n?a=1       │ cd",
    "ab │            │ cd",
    "ab │Copy its    │ cd",
    "ab │address.    │ cd",
    "ab └────────────┘ cd",
)
SHEET_LINK = "https://example.test/sign?a=1"


def _drag(grid, first, last, now: float = 0.0) -> CellSelection:
    """Mark from FIRST to LAST as a Ctrl+Shift drag does."""

    selection = CellSelection()
    selection.press(grid, first, now)
    selection.drag(last)
    assert selection.release()
    return selection


def _double_click(grid, cell, gap: float = 0.2) -> CellSelection:
    """Two Ctrl+Shift presses on CELL, GAP seconds apart."""

    selection = CellSelection()
    selection.press(grid, cell, 10.0)
    assert selection.release()
    selection.press(grid, cell, 10.0 + gap)
    assert selection.release()
    return selection


def test_a_drag_marks_text_in_reading_order_within_its_panel():
    # From the link's first character to its last, either way, the two
    # rows cut at the frame's inner width go on without a line break, and
    # neither the frame nor the text beside it is taken.
    for first, last in (((4, 3), (8, 5)), ((8, 5), (4, 3))):
        selection = _drag(SHEET, first, last)
        assert selection.columns == (4, 15)
        assert selection.spans() == ((3, 4, 15), (4, 4, 15), (5, 4, 8))
        assert selection.text(SHEET) == SHEET_LINK
    # Past the frame the pointer is kept to the panel; into the blank row
    # below, the link's last row ends with a line break.
    assert _drag(SHEET, (4, 3), (19, 5)).text(SHEET) == SHEET_LINK
    assert _drag(SHEET, (4, 3), (6, 6)).text(SHEET) == SHEET_LINK + "\n"
    # Rows of prose keep their line breaks, without their trailing blanks;
    # part of a row is the part marked.
    assert _drag(SHEET, (4, 7), (11, 8)).text(SHEET) == "Copy its\naddress."
    assert _drag(SHEET, (6, 4), (9, 4)).text(SHEET) == "e.te"
    assert _drag(SHEET, (9, 4), (5, 5)).text(SHEET) == "est/sign?"
    # Outside the frame the panel is the text beside it.
    assert _drag(SHEET, (0, 1), (2, 2)).text(SHEET) == "ab\nab"
    # Blank rows between text are empty lines.
    assert _drag(_cells("a  ", "   ", "b  "), (0, 0), (0, 2)).text(
        _cells("a  ", "   ", "b  ")) == "a\n\nb"


def test_a_double_click_marks_the_word_under_it_across_cut_rows():
    # Anywhere on the link, a double click marks all of it: a word goes on
    # into the next row from the frame's inner edge, and back.
    for cell in ((4, 3), (9, 4), (15, 4), (8, 5)):
        selection = _double_click(SHEET, cell)
        assert not selection.dragging
        assert (selection.anchor, selection.focus) == ((4, 3), (8, 5))
        assert selection.text(SHEET) == SHEET_LINK
    # A word of prose is the run between blanks.
    assert _double_click(SHEET, (5, 7)).text(SHEET) == "Copy"
    assert _double_click(SHEET, (11, 8)).text(SHEET) == "address."
    # On a blank, or presses too far apart, the second press starts a drag.
    selection = _double_click(SHEET, (10, 2))
    assert selection.spans() == ((2, 10, 10),)
    assert selection.text(SHEET) == ""
    assert _double_click(SHEET, (9, 4), gap=0.6).text(SHEET) == "e"


def test_a_panel_ends_at_rules_or_the_screen():
    assert panel_columns(SHEET, (9, 4)) == (4, 15)
    assert panel_columns(SHEET, (1, 4)) == (0, 2)
    assert panel_columns(SHEET, (18, 4)) == (17, 19)
    # A rule is a panel of its own, and a scroll bar's block elements end
    # a panel as a frame does.
    assert panel_columns(SHEET, (3, 4)) == (3, 3)
    assert panel_columns(_cells("text ░ more"), (1, 0)) == (0, 4)
    # A row without rules is one panel.
    assert panel_columns(_cells("one row"), (4, 0)) == (0, 6)
    assert word_at(SHEET, (3, 4), (3, 3)) is None


def test_copied_text_takes_a_wide_character_once():
    lead = ("日", 7, 0, ATTR_WIDE)
    tail = ("", 7, 0, ATTR_CONTINUATION)
    grid = [[lead, tail, ("x", 7, 0, 0)], [("y", 7, 0, 0), lead, tail]]
    assert selection_text(grid, ((0, 0, 2),), 2) == "日x"
    assert selection_text(grid, ((1, 0, 2),), 2) == "y日"
    # A row ending in a wide character's second cell reaches the panel's
    # edge, so the rows join.
    assert selection_text([[lead, tail], [("z", 7, 0, 0), (" ", 7, 0, 0)]],
                          ((0, 0, 1), (1, 0, 1)), 1) == "日z"
    # After a resize, rows and cells off the grid give nothing.
    assert selection_text(grid, ((0, 0, 9), (5, 0, 2)), 9) == "日x\n"


def test_cell_selection_follows_the_press_drag_and_release():
    selection = CellSelection()
    assert selection.spans() == ()
    assert selection.text(SHEET) == ""
    assert not selection.drag((5, 5))
    assert not selection.release()
    selection.press(SHEET, (5, 3), 0.0)
    assert selection.held and selection.dragging
    assert selection.spans() == ((3, 5, 5),)
    assert selection.drag((1, 4))
    # Kept to the panel, the same cell twice moves nothing.
    assert selection.focus == (4, 4)
    assert not selection.drag((2, 4))
    assert selection.spans() == ((3, 5, 15), (4, 4, 4))
    assert selection.release()
    assert not selection.drag((9, 9))
    assert selection.clear()
    assert not selection.clear()
    assert selection.spans() == ()
    # The cell under a pixel, kept on the grid.
    assert cell_at((25, 41), 10, 20, 80, 24) == (2, 2)
    assert cell_at((-3, 9999), 10, 20, 80, 24) == (0, 23)


def _scrap(takes: str, store: dict):
    """A scrap module whose system clipboard takes text only as TAKES, as
    SDL2's takes only CLIPBOARD_TEXT_TYPE: other types are refused on put
    and read nothing on get."""

    def put(kind, data):
        if kind != takes:
            raise RuntimeError("content could not be placed in clipboard.")
        store[kind] = data

    return SimpleNamespace(
        init=lambda: store.setdefault("open", True),
        get_init=lambda: store.get("open", False),
        put=put,
        get=lambda kind: store.get(kind) if kind == takes else None,
    )


def test_host_clipboard_round_trip_and_its_absence():
    # Text goes as UTF-8 under the type SDL2's scrap takes, and under
    # SCRAP_TEXT where a scrap module takes only that.
    for takes in (CLIPBOARD_TEXT_TYPE, "text/plain"):
        store = {}
        clipboard = HostClipboard(
            SimpleNamespace(scrap=_scrap(takes, store), SCRAP_TEXT="text/plain")
        )
        assert clipboard.get_text() is None
        assert clipboard.put_text("https://example.test/é")
        assert store[takes] == "https://example.test/é".encode("utf-8")
        assert clipboard.get_text() == "https://example.test/é"

    def refuse():
        raise RuntimeError("no clipboard on this display")

    absent = HostClipboard(SimpleNamespace(
        scrap=SimpleNamespace(init=refuse, get_init=lambda: False),
        SCRAP_TEXT="text/plain",
    ))
    assert not absent.put_text("x")
    assert absent.get_text() is None


# Programs that hold or read the clipboard on a private X server: the
# viewer's HostClipboard through the real pygame and SDL, and Tk, standing in
# for any other program, such as a browser.
_VIEWER_PUTS = r"""
import sys, time, pygame, session_viewer
pygame.display.init(); pygame.display.set_mode((64, 32))
print(session_viewer.HostClipboard(pygame).put_text(sys.argv[1]), flush=True)
end = time.monotonic() + 30
while time.monotonic() < end:
    # SDL turns the SIGTERM that ends this program into a QUIT event.
    if any(event.type == pygame.QUIT for event in pygame.event.get()):
        break
    time.sleep(0.01)
"""
_VIEWER_GETS = r"""
import json, pygame, session_viewer
pygame.display.init(); pygame.display.set_mode((64, 32))
print(json.dumps(session_viewer.HostClipboard(pygame).get_text()), flush=True)
"""
_OTHER_GETS = "import tkinter; r = tkinter.Tk(); r.withdraw(); print(r.clipboard_get(), end='')"
_OTHER_PUTS = (
    "import sys, tkinter; r = tkinter.Tk(); r.withdraw(); r.clipboard_clear(); "
    "r.clipboard_append(sys.argv[1]); r.update(); print('ready', flush=True); "
    "r.after(30000, r.destroy); r.mainloop()"
)


def test_host_clipboard_reaches_other_programs_on_an_x_server():
    # What the viewer copies another program pastes, and what another
    # program copies the viewer reads, through a real X server's clipboard.
    xvfb = shutil.which("Xvfb")
    if xvfb is None:
        pytest.skip("no Xvfb to run a private X server")
    pytest.importorskip("tkinter")
    root = Path(__file__).resolve().parents[1]
    ready, announce = os.pipe()
    server = subprocess.Popen(
        [xvfb, "-displayfd", str(announce), "-screen", "0", "320x200x24", "-nolisten", "tcp"],
        pass_fds=(announce,), stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
    )
    os.close(announce)
    try:
        display = os.read(ready, 16).decode().strip()
        assert display.isdigit()
        env = {**os.environ, "DISPLAY": f":{display}", "PYTHONPATH": str(root),
               "PYGAME_HIDE_SUPPORT_PROMPT": "1"}
        env.pop("SDL_VIDEODRIVER", None)
        copied = "https://bsky.social/oauth/authorize?client_id=http%3A%2F%2Flocalhost&x=é"
        viewer = subprocess.Popen([sys.executable, "-c", _VIEWER_PUTS, copied], env=env,
                                  cwd=root, stdout=subprocess.PIPE, text=True)
        try:
            assert viewer.stdout.readline().strip() == "True"
            other = subprocess.run([sys.executable, "-c", _OTHER_GETS], env=env,
                                   capture_output=True, text=True, timeout=60)
            assert other.stdout == copied, other.stderr[-500:]
        finally:
            viewer.terminate()
            viewer.wait(timeout=30)
        pasted = "http://127.0.0.1/?iss=https%3A%2F%2Fbsky.social&state=s1&code=c1"
        other = subprocess.Popen([sys.executable, "-c", _OTHER_PUTS, pasted], env=env,
                                 stdout=subprocess.PIPE, text=True)
        try:
            assert other.stdout.readline().strip() == "ready"
            viewer = subprocess.run([sys.executable, "-c", _VIEWER_GETS], env=env, cwd=root,
                                    capture_output=True, text=True, timeout=60)
            assert json.loads(viewer.stdout.strip().splitlines()[-1]) == pasted, \
                viewer.stderr[-500:]
        finally:
            other.terminate()
            other.wait(timeout=30)
    finally:
        server.terminate()
        server.wait(timeout=30)
        os.close(ready)


def test_paste_goes_as_typed_text_marked_as_a_paste():
    assert paste_text("a\r\nb\rc\x00") == "a\nb\nc"
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(pygame, client)
    assert not keyboard.paste("")
    assert keyboard.paste("http://127.0.0.1/?code=x")
    assert client.requests == [
        ("send_text", {"text": "http://127.0.0.1/?code=x", "paste": True,
                       "generation": 0}),
    ]


def test_failed_or_full_input_retention_is_visible():
    pygame = _FakePygame()
    failed = _RecordingClient(responses=("failed",))
    keyboard = _GuestKeyboardForwarder(pygame, failed)
    assert keyboard.key_down(_key_event(pygame.K_RETURN))
    assert keyboard.pending_events == 0
    assert "failed" in keyboard.last_error

    blocked = _RecordingClient(responses=("backpressured",))
    keyboard = _GuestKeyboardForwarder(
        pygame,
        blocked,
        max_pending_events=1,
    )
    assert keyboard.key_down(_key_event(pygame.K_RETURN))
    assert keyboard.text_input(SimpleNamespace(text="x"))
    assert keyboard.pending_events == 1
    assert "retention full" in keyboard.last_error

    # Even if the older retained event drains in this same frame, the dropped
    # input remains visible until a reset/generation change acknowledges it.
    keyboard.flush_pending()
    assert keyboard.pending_events == 0
    assert "retention full" in keyboard.last_error


def test_reset_generation_rejects_and_discards_retained_old_input():
    pygame = _FakePygame()
    client = _RecordingClient(responses=("backpressured", "stale_generation"))
    keyboard = _GuestKeyboardForwarder(pygame, client, generation=3)

    assert keyboard.key_down(_key_event(pygame.K_RETURN))
    assert keyboard.pending_events == 1
    keyboard.flush_pending()

    assert keyboard.pending_events == 0
    assert "stale_generation" in keyboard.last_error
    keyboard.set_generation(4)
    assert keyboard.generation == 4
    assert keyboard.last_error is None


def test_retained_display_state_promotes_only_an_accepted_offer():
    state = _RetainedDisplayState()
    first = _display_offer(1)

    state.stage(first, 7)

    assert state.since_offer == 0
    assert state.pending_offer is first
    assert state.pending_generation == 7
    assert state.frame_plane is first.retained
    assert state.retained_plane is None

    assert state.finish_presentation(
        {"status": "stale_display", "presented": False}
    ) is None
    assert state.since_offer == 0
    assert state.pending_offer is None
    assert state.retained_plane is None

    state.stage(first, 7)
    state.stage_frame_hit_map(first, ())
    assert state.finish_presentation(
        {"status": "presented", "presented": True, "revision": 11}
    ) == 11
    assert state.since_offer == first.offer_id
    assert state.pending_offer is None
    assert state.retained_plane is first.retained
    assert state.frame_plane is first.retained
    assert state.presented_offer is first
    assert state.base_offer_id == first.offer_id

    second = _display_offer(2, char="Y")
    state.stage(second, 9)
    assert state.since_offer == first.offer_id
    assert state.retained_plane is first.retained
    assert state.frame_plane is second.retained
    assert state.finish_presentation(
        {"status": "stale_generation", "presented": False}
    ) is None
    assert state.since_offer == first.offer_id
    assert state.pending_offer is None
    assert state.retained_plane is None
    assert state.base_offer_id == 0

    state.stage(second, 9)
    state.stage_frame_hit_map(second, ())
    assert state.finish_presentation(
        {"status": "duplicate", "presented": True, "revision": 12}
    ) == 12
    assert state.since_offer == second.offer_id
    assert state.retained_plane is second.retained

    state.reset()
    assert state.since_offer == second.offer_id
    assert state.retained_plane is None
    assert state.base_offer_id == 0
    with pytest.raises(RuntimeError, match="did not advance"):
        state.stage(_display_offer(second.offer_id), 10)
    with pytest.raises(RuntimeError, match="did not advance"):
        state.stage(_display_offer(first.offer_id), 10)


def test_display_resource_cache_verifies_incremental_bytes_and_reuses_exact_identity():
    data = b"\x01\x02\x03\x04\x05\x06\x07\x08"
    first = _image_offer(data, offer_id=1)
    client = _RecordingClient(
        responses=(
            _resource_chunk_response(first, data, offset=0, chunk=data[:3]),
            _resource_chunk_response(first, data, offset=3, chunk=data[3:]),
        )
    )

    class Surface:
        @staticmethod
        def get_size():
            return 2, 1

    decoded = []
    pygame = SimpleNamespace(
        image=SimpleNamespace(
            frombuffer=lambda payload, size, mode: (
                decoded.append((payload, size, mode)) or Surface()
            )
        )
    )
    cache = _DisplayResourceCache()
    cache.stage(first, 7)

    assert cache.fetch_pending_chunk(client, pygame, first, 7) == "progress"
    assert cache.fetch_pending_chunk(client, pygame, first, 7) == "ready"
    assert cache.pending_ready(first, 7)
    manifest = first.retained.resources[0]
    surface = cache.pending_surfaces(first, 7)[manifest.key]
    assert isinstance(surface, Surface)
    assert decoded == [(data, (2, 1), "RGBA")]
    assert isinstance(decoded[0][0], bytearray)
    assert [request[1]["offset"] for request in client.requests] == [0, 3]
    assert [request[1]["max_bytes"] for request in client.requests] == [8, 5]

    cache.promote(first, 7)
    successor = _image_offer(data, offer_id=2)
    cache.stage(successor, 7)
    assert cache.pending_ready(successor, 7)
    assert cache.pending_surfaces(successor, 7)[manifest.key] is surface
    assert len(client.requests) == 2


def test_display_resource_cache_rejections_are_data_free_and_frames_wait_for_bytes():
    data = b"\x10\x20\x30\x40\x50\x60\x70\x80"
    offer = _image_offer(data)
    cache = _DisplayResourceCache()
    cache.stage(offer, 2)
    client = _RecordingClient(
        responses=({"status": "stale_display", "available": False},)
    )

    assert cache.fetch_pending_chunk(
        client,
        SimpleNamespace(image=SimpleNamespace()),
        offer,
        2,
    ) == "stale_display"
    assert not cache.pending_ready(offer, 2)

    state = _RetainedDisplayState()
    state.stage(offer, 2)
    state.stage_frame_hit_map(offer, ())
    with pytest.raises(RuntimeError, match="resources were not ready"):
        state.finish_presentation(
            {"status": "presented", "presented": True, "revision": 3}
        )


def test_display_resource_cache_keeps_old_surface_until_successor_promotion():
    first_data = b"\x01\x01\x01\x01\x02\x02\x02\x02"
    next_data = b"\x03\x03\x03\x03\x04\x04\x04\x04"
    first = _image_offer(first_data, offer_id=1, resource_id=9)
    successor = _image_offer(next_data, offer_id=2, resource_id=10)

    class Surface:
        def __init__(self, payload):
            self.payload = payload

        @staticmethod
        def get_size():
            return 2, 1

    pygame = SimpleNamespace(
        image=SimpleNamespace(
            frombuffer=lambda payload, _size, _mode: Surface(payload)
        )
    )
    cache = _DisplayResourceCache()
    cache.stage(first, 1)
    assert cache.fetch_pending_chunk(
        _RecordingClient(
            (_resource_chunk_response(first, first_data, offset=0, chunk=first_data),)
        ),
        pygame,
        first,
        1,
    ) == "ready"
    cache.promote(first, 1)
    first_key = first.retained.resources[0].key
    first_surface = cache.acknowledged_surfaces[first_key]

    cache.stage(successor, 1)
    assert cache.acknowledged_surfaces[first_key] is first_surface
    assert cache.fetch_pending_chunk(
        _RecordingClient(
            (
                _resource_chunk_response(
                    successor,
                    next_data,
                    offset=0,
                    chunk=next_data,
                ),
            )
        ),
        pygame,
        successor,
        1,
    ) == "ready"
    assert cache.acknowledged_surfaces[first_key] is first_surface

    successor_key = successor.retained.resources[0].key
    successor_surface = cache.pending_surfaces(successor, 1)[successor_key]
    cache.promote(successor, 1)
    assert cache.acknowledged_surfaces == {successor_key: successor_surface}


def test_display_resource_cache_rejects_nonprogressing_or_mismatched_chunks():
    data = b"\x11\x12\x13\x14\x15\x16\x17\x18"
    offer = _image_offer(data)
    bad = _resource_chunk_response(offer, data, offset=0, chunk=data[:4])
    bad["next_offset"] = 0
    cache = _DisplayResourceCache()
    cache.stage(offer, 5)

    with pytest.raises(RuntimeError, match="forward progress"):
        cache.fetch_pending_chunk(
            _RecordingClient((bad,)),
            SimpleNamespace(image=SimpleNamespace()),
            offer,
            5,
        )


def test_real_pygame_verified_buffer_flows_into_image_compositor_with_alpha():
    pygame = pytest.importorskip("pygame")
    data = bytes((200, 0, 0, 128, 0, 200, 0, 255))
    offer = _image_offer(data, opacity=128)
    cache = _DisplayResourceCache()
    cache.stage(offer, 3)

    assert cache.fetch_pending_chunk(
        _RecordingClient(
            (_resource_chunk_response(offer, data, offset=0, chunk=data),)
        ),
        pygame,
        offer,
        3,
    ) == "ready"
    destination = pygame.Surface((2, 1))
    destination.fill((0, 0, 0))
    session_viewer.composite_draw_plane(
        pygame,
        destination,
        offer.retained,
        object(),
        2,
        1,
        resource_surfaces=cache.pending_surfaces(offer, 3),
    )

    red = tuple(destination.get_at((0, 0)))[:3]
    green = tuple(destination.get_at((1, 0)))[:3]
    assert 45 <= red[0] <= 55 and red[1:] == (0, 0)
    assert 95 <= green[1] <= 105 and (green[0], green[2]) == (0, 0)


def test_retained_display_reset_clears_fallback_and_input_context():
    client = _RecordingClient(responses=("backpressured",))
    keyboard = _GuestKeyboardForwarder(
        _FakePygame(),
        client,
        generation=3,
        display_required=True,
    )
    state = _RetainedDisplayState()
    offer = _display_offer(1)
    state.stage(offer, 3)
    state.stage_frame_hit_map(offer, ())
    state.finish_presentation(
        {"status": "presented", "presented": True, "revision": 4}
    )
    keyboard.acknowledge_display_offer(offer.offer_id, offer.scope)
    assert keyboard.key_down(_key_event(_FakePygame.K_RETURN))
    assert keyboard.pending_events == 1

    state.reset()
    keyboard.clear_display_context(waiting=True)

    assert state.since_offer == offer.offer_id
    assert state.retained_plane is None
    assert keyboard.display_ack is None
    assert keyboard.pending_events == 0
    requests_before_waiting_input = list(client.requests)
    assert keyboard.text_input(SimpleNamespace(text="stale"))
    assert client.requests == requests_before_waiting_input
    assert "waiting" in keyboard.last_error


def test_screen_offer_changes_rebuild_from_the_presented_offer():
    pygame = _FakePygame()
    keyboard = _GuestKeyboardForwarder(
        pygame, _RecordingClient(), generation=3, display_required=True
    )
    terminal = VirtualTerminal(cols=1, rows=1)
    state = _RetainedDisplayState()
    presented = _display_offer(1, char="A")
    state.stage(presented, 3)
    state.stage_frame_hit_map(presented, ())
    state.finish_presentation({"status": "presented", "presented": True, "revision": 4})
    offered = _display_offer(3, char="B")
    update = {
        "changed": True,
        "generation": 3,
        "revision": 4,
        "display_offer": display_offer_to_wire(offered, base=presented),
    }
    assert update["display_offer"]["base_offer_id"] == presented.offer_id

    _accept_screen_update(
        update,
        display_holder=True,
        terminal=terminal,
        keyboard=keyboard,
        display_state=state,
        revision=4,
    )

    assert state.pending_offer == offered
    assert terminal.grid[0][0][0] == "B"
    # A viewer that dropped its presented offer cannot rebuild the changes.
    state.reset()
    with pytest.raises(ValueError, match="does not hold"):
        _accept_screen_update(
            update,
            display_holder=True,
            terminal=terminal,
            keyboard=keyboard,
            display_state=state,
            revision=4,
        )


def test_screen_cell_fallback_clears_plane_but_offer_cell_wins_when_present():
    pygame = _FakePygame()
    client = _RecordingClient()
    keyboard = _GuestKeyboardForwarder(
        pygame,
        client,
        generation=3,
        display_required=True,
    )
    terminal = VirtualTerminal(cols=1, rows=1)
    state = _RetainedDisplayState()
    acknowledged = _display_offer(1, char="A")
    state.stage(acknowledged, 3)
    state.stage_frame_hit_map(acknowledged, ())
    state.finish_presentation(
        {"status": "presented", "presented": True, "revision": 4}
    )
    keyboard.acknowledge_display_offer(
        acknowledged.offer_id, acknowledged.scope
    )

    fallback = _display_offer(4, char="F").cell
    revision, resized = _accept_screen_update(
        {
            "changed": True,
            "generation": 3,
            "revision": 5,
            "snapshot": snapshot_to_wire(fallback),
        },
        display_holder=True,
        terminal=terminal,
        keyboard=keyboard,
        display_state=state,
        revision=4,
    )

    assert (revision, resized) == (5, False)
    assert terminal.grid[0][0][0] == "F"
    assert state.since_offer == acknowledged.offer_id
    assert state.retained_plane is None
    assert keyboard.display_ack is None

    baseline = _display_offer(5, char="B").cell
    offered = _display_offer(2, char="O")
    revision, resized = _accept_screen_update(
        {
            "changed": True,
            "generation": 3,
            "revision": 6,
            "snapshot": snapshot_to_wire(baseline),
            "display_offer": display_offer_to_wire(offered),
        },
        display_holder=True,
        terminal=terminal,
        keyboard=keyboard,
        display_state=state,
        revision=revision,
    )

    assert (revision, resized) == (6, False)
    assert terminal.grid[0][0][0] == "O"
    assert state.since_offer == acknowledged.offer_id
    assert state.pending_offer == offered
    assert state.frame_plane == offered.retained
    assert keyboard.display_ack is None


def test_screen_response_shape_is_current_and_fail_closed():
    terminal = VirtualTerminal(cols=1, rows=1)
    keyboard = _GuestKeyboardForwarder(
        _FakePygame(), _RecordingClient(), generation=1
    )
    state = _RetainedDisplayState()

    with pytest.raises(RuntimeError, match="invalid response shape"):
        _accept_screen_update(
            {
                "changed": False,
                "generation": 1,
                "revision": 0,
                "extra": None,
            },
            display_holder=True,
            terminal=terminal,
            keyboard=keyboard,
            display_state=state,
            revision=0,
        )
    with pytest.raises(RuntimeError, match="does not match"):
        _accept_screen_update(
            {"changed": True, "generation": 1, "revision": 0},
            display_holder=True,
            terminal=terminal,
            keyboard=keyboard,
            display_state=state,
            revision=0,
        )
    with pytest.raises(TypeError, match="not bool"):
        _accept_screen_update(
            {"changed": False, "generation": 1, "revision": True},
            display_holder=True,
            terminal=terminal,
            keyboard=keyboard,
            display_state=state,
            revision=0,
        )
    with pytest.raises(RuntimeError, match="refresh returned no CELL"):
        _accept_screen_update(
            {"changed": False, "generation": 1, "revision": 0},
            display_holder=True,
            terminal=terminal,
            keyboard=keyboard,
            display_state=state,
            revision=-1,
        )


def test_status_invalidation_forces_refresh_before_another_flip():
    keyboard = _GuestKeyboardForwarder(
        _FakePygame(),
        _RecordingClient(),
        generation=1,
        display_required=True,
    )
    state = _RetainedDisplayState()
    offer = _display_offer(1)
    state.stage(offer, 1)
    state.stage_frame_hit_map(offer, ())
    state.finish_presentation(
        {"status": "presented", "presented": True, "revision": 3}
    )
    keyboard.acknowledge_display_offer(offer.offer_id, offer.scope)
    state.stage(_display_offer(2), 1)
    keyboard.begin_display_offer()

    revision, refresh = _accept_status_update(
        {"generation": 2, "rich_terminal": {"display_required": True}},
        keyboard=keyboard,
        display_state=state,
        revision=4,
    )

    assert (revision, refresh) == (-1, True)
    assert keyboard.generation == 2
    assert keyboard.display_ack is None
    assert state.since_offer == offer.offer_id
    assert state.pending_offer is None
    assert state.retained_plane is None


def test_offer_transition_retains_keyboard_order_until_current_physical_ack():
    pygame = _FakePygame()
    client = _RecordingClient(responses=("backpressured", "progress"))
    keyboard = _GuestKeyboardForwarder(
        pygame, client, generation=5, display_required=True,
    )
    old_offer = _display_offer(1)
    new_offer = _display_offer(2)
    keyboard.acknowledge_display_offer(old_offer.offer_id, old_offer.scope)

    assert keyboard.key_down(_key_event(pygame.K_RETURN))
    assert keyboard.pending_events == 1
    keyboard.begin_display_offer()
    assert keyboard.pending_events == 1
    assert keyboard.display_ack is None

    requests_before_ack = list(client.requests)
    assert keyboard.text_input(SimpleNamespace(text="é"))
    keyboard.flush_pending()
    assert client.requests == requests_before_ack
    assert keyboard.pending_events == 2

    keyboard.acknowledge_display_offer(new_offer.offer_id, new_offer.scope)
    assert keyboard.text_input(SimpleNamespace(text="current"))
    assert client.requests == requests_before_ack
    keyboard.flush_pending()
    assert keyboard.pending_events == 0
    proof = {
        "generation": 5, "display_offer_id": new_offer.offer_id,
        "display_scope": display_scope_to_wire(new_offer.scope),
    }
    assert client.requests[1:] == [
        ("send_key", {"key": "enter", **proof}),
        ("send_text", {"text": "é", **proof}),
        ("send_text", {"text": "current", **proof}),
    ]


@pytest.mark.parametrize("changed", [
    {"attachment_epoch": 2}, {"session_id": 3},
    {"presentation_epoch": 1}, {"geometry_generation": 1},
    {"model_revision": 0, "cell_revision": 0, "retained_revision": 0},
    {"cell_revision": 0}, {"retained_revision": 0}, {"retained_revision": None},
])
def test_keyboard_retention_cannot_cross_display_context_change(changed):
    client = _RecordingClient(responses=("backpressured",))
    keyboard = _GuestKeyboardForwarder(_FakePygame(), client, display_required=True)
    old = _display_offer(1)
    keyboard.acknowledge_display_offer(old.offer_id, old.scope)
    keyboard.text_input(SimpleNamespace(text="old"))
    keyboard.begin_display_offer()
    keyboard.text_input(SimpleNamespace(text="also old"))
    new = _display_offer(2)
    keyboard.acknowledge_display_offer(new.offer_id, replace(new.scope, **changed))
    keyboard.flush_pending()
    assert keyboard.pending_events == 0
    assert len(client.requests) == 1


def test_transition_discards_click_proof_but_keeps_bounded_keyboard_intentions():
    client = _RecordingClient(responses=("backpressured",))
    keyboard = _GuestKeyboardForwarder(
        _FakePygame(), client, display_required=True, max_pending_events=2,
    )
    old = _display_offer(1)
    keyboard.acknowledge_display_offer(old.offer_id, old.scope)
    keyboard._request_input("send_control_event", owner_id=1, owner_generation=1,
                            control_id=1)
    keyboard.text_input(SimpleNamespace(text="a"))
    keyboard.begin_display_offer()
    assert keyboard.pending_events == 1
    keyboard.text_input(SimpleNamespace(text="b"))
    keyboard.text_input(SimpleNamespace(text="overflow"))
    assert keyboard.pending_events == 2
    assert "retention full" in keyboard.last_error
    keyboard._request_input("send_control_event", owner_id=1, owner_generation=1,
                            control_id=1)
    keyboard.flush_pending()
    assert len(client.requests) == 1
    new = _display_offer(2)
    keyboard.acknowledge_display_offer(new.offer_id, new.scope)
    keyboard.flush_pending()
    assert [params["text"] for _, params in client.requests[1:]] == ["a", "b"]


@pytest.mark.parametrize("invalidate", ["generation", "lease", "context", "required"])
def test_authority_reset_discards_keyboard_waiting_for_a_frame(invalidate):
    client = _RecordingClient(responses=("backpressured",))
    keyboard = _GuestKeyboardForwarder(_FakePygame(), client, display_required=True)
    old = _display_offer(1)
    keyboard.acknowledge_display_offer(old.offer_id, old.scope)
    keyboard.text_input(SimpleNamespace(text="old"))
    keyboard.begin_display_offer()
    if invalidate == "generation":
        keyboard.set_generation(1)
    elif invalidate == "lease":
        keyboard.set_input_enabled(False)
        keyboard.set_input_enabled(True)
    elif invalidate == "context":
        keyboard.clear_display_context(waiting=True)
    else:
        keyboard.set_display_required(False)
        keyboard.set_display_required(True)
    keyboard.text_input(SimpleNamespace(text="before first ACK"))
    assert keyboard.pending_events == 0
    new = _display_offer(2)
    keyboard.acknowledge_display_offer(new.offer_id, new.scope)
    keyboard.flush_pending()
    assert len(client.requests) == 1


def test_stale_display_is_nonfatal_but_invalidates_input_proof():
    pygame = _FakePygame()
    client = _RecordingClient(responses=("stale_display",))
    keyboard = _GuestKeyboardForwarder(
        pygame,
        client,
        generation=8,
        display_required=True,
    )
    offer = _display_offer(1)
    keyboard.acknowledge_display_offer(offer.offer_id, offer.scope)

    assert keyboard.text_input(SimpleNamespace(text="x"))

    assert keyboard.display_ack is None
    assert keyboard.pending_events == 0
    assert "stale_display" in keyboard.last_error
    request_count = len(client.requests)
    assert keyboard.text_input(SimpleNamespace(text="y"))
    assert len(client.requests) == request_count


def test_periodic_display_reclaim_transitions_busy_observer_to_holder():
    assert DISPLAY_CLAIM_RETRY_SECONDS == 0.25
    client = _RecordingClient(
        responses=(
            {"status": "display_busy", "claimed": False},
            {"status": "claimed", "claimed": True},
        )
    )
    keyboard = _GuestKeyboardForwarder(
        _FakePygame(),
        client,
        generation=4,
        input_enabled=False,
        display_required=True,
    )
    state = _RetainedDisplayState()
    acknowledged = _display_offer(1)
    state.stage(acknowledged, 4)
    state.stage_frame_hit_map(acknowledged, ())
    state.finish_presentation(
        {"status": "presented", "presented": True, "revision": 5}
    )
    pending = _display_offer(2)
    state.stage(pending, 4)

    holder, revision, refresh = _retry_display_claim(
        client,
        keyboard=keyboard,
        display_state=state,
        revision=5,
    )
    assert (holder, revision, refresh) == (False, 5, False)
    assert not keyboard.input_enabled

    keyboard.acknowledge_display_offer(pending.offer_id, pending.scope)
    assert keyboard._enqueue_input("send_text", {"text": "old"})
    holder, revision, refresh = _retry_display_claim(
        client,
        keyboard=keyboard,
        display_state=state,
        revision=revision,
    )

    assert (holder, revision, refresh) == (True, -1, True)
    assert keyboard.input_enabled
    assert keyboard.display_ack is None
    assert keyboard.pending_events == 0
    assert state.since_offer == acknowledged.offer_id
    assert state.pending_offer is None
    assert state.retained_plane is None
    assert client.requests == [
        ("claim_display", {}),
        ("claim_display", {}),
    ]


def test_periodic_display_reclaim_rejects_malformed_claim():
    client = _RecordingClient(
        responses=({"status": "claimed", "claimed": True, "extra": 3},)
    )
    keyboard = _GuestKeyboardForwarder(_FakePygame(), client)
    with pytest.raises(RuntimeError, match="invalid response shape"):
        _retry_display_claim(
            client,
            keyboard=keyboard,
            display_state=_RetainedDisplayState(),
            revision=0,
        )
    assert not keyboard.input_enabled


def test_terminal_composition_orders_cell_draw_plane_then_cursor(monkeypatch):
    events = []
    surface = object()
    plane = _display_offer().retained

    class Terminal:
        cols = 2
        rows = 2
        cx = 1
        cy = 1
        cursor_visible = True
        _lock = nullcontext()

        def render(
            self,
            pygame_module,
            font,
            cell_width,
            cell_height,
            *,
            show_cursor,
            _cache,
            covered,
        ):
            # This plane has no opaque GLYPH_RUN, so CELL covers every cell.
            assert covered == bytearray(self.cols * self.rows)
            events.append(("cell", show_cursor))
            return surface

    class Draw:
        @staticmethod
        def rect(target, color, rectangle):
            events.append(("cursor", target, color, rectangle))

    pygame = SimpleNamespace(draw=Draw())

    def composite(*args):
        assert args[1] is surface
        assert args[2] is plane
        events.append(("draw",))

    monkeypatch.setattr(session_viewer, "composite_draw_plane", composite)

    assert compose_terminal_frame(
        pygame,
        Terminal(),
        object(),
        6,
        10,
        retained_plane=plane,
        show_cursor=True,
    ) is surface
    assert events == [
        ("cell", False),
        ("draw",),
        ("cursor", surface, (255, 255, 255), (6, 18, 6, 2)),
    ]


def test_reference_sink_present_occurs_only_after_draw_and_flip():
    events = []
    offer = _display_offer(3)

    class Display:
        @staticmethod
        def flip():
            events.append("flip")

    class Client:
        @staticmethod
        def request(method, **params):
            events.append((method, params))
            return {"status": "presented", "presented": True, "revision": 9}

    result = draw_flip_and_present(
        SimpleNamespace(display=Display()),
        Client(),
        lambda: events.append("draw"),
        offer=offer,
        generation=7,
    )

    assert result == {"status": "presented", "presented": True, "revision": 9}
    assert events == [
        "draw",
        "flip",
        (
            "present",
            {
                "generation": 7,
                "display_offer_id": offer.offer_id,
                "display_scope": display_scope_to_wire(offer.scope),
            },
        ),
    ]


def test_quit_draw_and_flip_failures_never_present():
    offer = _display_offer()
    client = _RecordingClient()
    flips = []

    class Display:
        @staticmethod
        def flip():
            flips.append("flip")

    pygame = SimpleNamespace(display=Display())
    draws = []
    assert draw_flip_and_present(
        pygame,
        client,
        lambda: draws.append("draw"),
        offer=offer,
        generation=1,
        active=False,
    ) is None
    assert draws == []
    assert flips == []
    assert client.requests == []

    def failed_draw():
        raise RuntimeError("draw failed")

    with pytest.raises(RuntimeError, match="draw failed"):
        draw_flip_and_present(
            pygame, client, failed_draw, offer=offer, generation=1
        )
    assert flips == []
    assert client.requests == []

    class FailedDisplay:
        @staticmethod
        def flip():
            raise RuntimeError("flip failed")

    with pytest.raises(RuntimeError, match="flip failed"):
        draw_flip_and_present(
            SimpleNamespace(display=FailedDisplay()),
            client,
            lambda: draws.append("drawn before failed flip"),
            offer=offer,
            generation=1,
        )
    assert client.requests == []


def test_status_only_flip_never_presents_and_present_shape_is_strict():
    client = _RecordingClient()
    flips = []
    pygame = SimpleNamespace(
        display=SimpleNamespace(flip=lambda: flips.append("flip"))
    )

    assert draw_flip_and_present(
        pygame,
        client,
        lambda: None,
        offer=None,
        generation=0,
    ) is None
    assert flips == ["flip"]
    assert client.requests == []

    assert _accepted_presentation_revision(
        {"status": "duplicate", "presented": True, "revision": 4}
    ) == 4
    assert _accepted_presentation_revision(
        {"status": "stale_generation", "presented": False}
    ) is None
    with pytest.raises(RuntimeError, match="invalid state"):
        _accepted_presentation_revision(
            {"status": "presented", "presented": False, "revision": 4}
        )
    with pytest.raises(RuntimeError, match="invalid shape"):
        _accepted_presentation_revision(
            {
                "status": "presented",
                "presented": True,
                "revision": 4,
                "extra": None,
            }
        )
    with pytest.raises(RuntimeError, match="invalid shape"):
        _accepted_presentation_revision(
            {"status": "stale_display", "presented": False, "extra": None}
        )
    with pytest.raises(TypeError, match="not bool"):
        _accepted_presentation_revision(
            {"status": "presented", "presented": True, "revision": True}
        )


def test_initial_shape_failure_closes_client_without_pygame_cleanup(
    monkeypatch,
):
    clients = []
    pygame_quits = []

    class Client:
        def __init__(self, *args, **kwargs):
            self.closed = False
            clients.append(self)

        def connect(self):
            pass

        def request(self, method, **params):
            assert method == "claim_display"
            return {"status": "claimed", "claimed": 1}

        def close(self):
            self.closed = True

    fake_pygame = SimpleNamespace(quit=lambda: pygame_quits.append(True))
    monkeypatch.setattr(session_viewer, "SessionClient", Client)
    monkeypatch.setitem(sys.modules, "pygame", fake_pygame)
    monkeypatch.setattr(sys, "argv", ["session_viewer.py"])

    assert session_viewer.main() == 2
    assert len(clients) == 1
    assert clients[0].closed
    assert pygame_quits == []


def test_pygame_initialization_failure_closes_client_and_pygame(monkeypatch):
    clients = []
    calls = []
    snapshot = snapshot_to_wire(_display_offer().cell)

    class Client:
        def __init__(self, *args, **kwargs):
            self.closed = False
            clients.append(self)

        def connect(self):
            pass

        def request(self, method, **params):
            if method == "claim_display":
                return {"status": "claimed", "claimed": True}
            if method == "display_cell_pixels":
                assert set(params) == {"cell_width", "cell_height"}
                return {"status": "selected", "selected": True}
            if method == "status":
                return {
                    "generation": 1,
                    "rich_terminal": {"display_required": False},
                }
            if method == "screen":
                return {
                    "changed": True,
                    "generation": 1,
                    "revision": 0,
                    "snapshot": snapshot,
                }
            raise AssertionError(method)

        def close(self):
            self.closed = True

    class Display:
        @staticmethod
        def init():
            calls.append("display.init")

    class Font:
        @staticmethod
        def init():
            calls.append("font.init")
            raise RuntimeError("font failed")

    fake_pygame = SimpleNamespace(
        display=Display(),
        font=Font(),
        quit=lambda: calls.append("pygame.quit"),
    )
    monkeypatch.setattr(session_viewer, "SessionClient", Client)
    monkeypatch.setitem(sys.modules, "pygame", fake_pygame)
    monkeypatch.setattr(sys, "argv", ["session_viewer.py"])

    assert session_viewer.main() == 2
    assert len(clients) == 1
    assert clients[0].closed
    assert calls == ["display.init", "font.init", "pygame.quit"]


def test_redraw_gate_composes_on_frame_inputs_and_flips_on_status():
    gate = _RedrawGate()
    plane = object()
    frame = (0, None, None, None, frozenset(), (4, 4))
    assert gate.decide(plane, frame, ("IDLE", 1), pending_offer=False) == (True, True)
    assert gate.decide(plane, frame, ("IDLE", 1), pending_offer=False) == (False, False)
    # Only the status line changed: reuse the composed frame, but flip.
    assert gate.decide(plane, frame, ("IDLE", 2), pending_offer=False) == (False, True)
    moved = (0, None, None, (True, 1, 0), frozenset(), (4, 4))
    assert gate.decide(plane, moved, ("IDLE", 2), pending_offer=False) == (True, True)
    # A replacement plane composes even when it is equal in value.
    assert gate.decide(object(), moved, ("IDLE", 2), pending_offer=False) == (True, True)
    replacement = object()
    gate.decide(replacement, moved, ("IDLE", 2), pending_offer=False)
    # Only a physical flip may acknowledge a pending offer.
    assert gate.decide(
        replacement, moved, ("IDLE", 2), pending_offer=True
    ) == (True, True)
    assert gate.decide(
        replacement, moved, ("IDLE", 2), pending_offer=False
    ) == (False, False)
    gate.force()
    assert gate.decide(
        replacement, moved, ("IDLE", 2), pending_offer=False
    ) == (True, True)


@pytest.mark.parametrize("name", APPEARANCE_NAMES)
def test_status_line_reports_state_errors_and_view_only(name):
    appearance = get_appearance(name)
    keyboard = SimpleNamespace(last_error=None)
    status = {"state": "idle", "steps": 1234567, "revision": 5, "clients": 2}
    assert _status_line(status, keyboard, True, appearance) == (
        "IDLE  steps 1,234,567  rev 5  clients 2",
        appearance.muted_text,
    )
    paused = dict(status, state="paused")
    assert _status_line(paused, keyboard, True, appearance)[1] == appearance.warning
    keyboard.last_error = "stale"
    text, color = _status_line(paused, keyboard, False, appearance)
    assert text.endswith("  VIEW ONLY  stale")
    assert color == appearance.error


def test_viewer_presents_only_the_rectangles_a_frame_changed(monkeypatch):
    pygame = pytest.importorskip("pygame")
    monkeypatch.setenv("SDL_VIDEODRIVER", "dummy")

    def snapshot(char):
        return TerminalSnapshot(
            cols=12,
            rows=4,
            cells=tuple(
                tuple(
                    TerminalCell(char if (row, col) == (2, 5) else "A",
                                 (200, 200, 200), (0, 0, 0), 0)
                    for col in range(12)
                )
                for row in range(4)
            ),
            cursor_col=0,
            cursor_row=0,
            cursor_visible=False,
            alternate_screen=False,
        )

    screens = []

    class Client:
        def __init__(self, *args, **kwargs):
            pass

        def connect(self):
            pass

        def request(self, method, **params):
            if method == "claim_display":
                return {"status": "claimed", "claimed": True}
            if method == "display_cell_pixels":
                assert set(params) == {"cell_width", "cell_height"}
                return {"status": "selected", "selected": True}
            if method == "display_layout_metrics":
                assert (params["min_control_rows"], params["list_row_height"]) == (2, 1)
                return {"status": "selected", "selected": True}
            if method == "status":
                return {
                    "generation": 1,
                    "state": "idle",
                    "steps": 7,
                    "revision": 1 if len(screens) >= 4 else 0,
                    "rich_terminal": {"display_required": False},
                }
            if method == "screen":
                screens.append(params)
                if len(screens) == 1:
                    return {"changed": True, "generation": 1, "revision": 0,
                            "snapshot": snapshot_to_wire(snapshot("A"))}
                if len(screens) == 4:
                    return {"changed": True, "generation": 1, "revision": 1,
                            "snapshot": snapshot_to_wire(snapshot("Z"))}
                return {"changed": False, "generation": 1,
                        "revision": 1 if len(screens) > 4 else 0}
            raise AssertionError(method)

        def close(self):
            pass

    frames = []
    compose = session_viewer.compose_terminal_frame_changes

    def recording_compose(*args, **kwargs):
        frames.append(compose(*args, **kwargs))
        return frames[-1]

    presented = []

    def check_window(changed):
        frame = frames[-1].surface
        window = pygame.display.get_surface().subsurface(frame.get_rect())
        assert pygame.image.tobytes(window, "RGBA") == pygame.image.tobytes(frame, "RGBA")
        presented.append(changed)

    flip, update = pygame.display.flip, pygame.display.update
    monkeypatch.setattr(session_viewer, "SessionClient", Client)
    monkeypatch.setattr(session_viewer, "compose_terminal_frame_changes", recording_compose)
    monkeypatch.setattr(pygame.display, "flip",
                        lambda: (flip(), check_window(None))[0])
    monkeypatch.setattr(pygame.display, "update",
                        lambda rects: (update(rects), check_window(list(rects)))[0])
    monkeypatch.setattr(
        sys, "argv", ["session_viewer.py", "--exit-after", "0.6", "--fps", "30"]
    )

    assert session_viewer.main() == 0
    # The first frame flips the whole window; the changed cell is then
    # repainted and only its rectangles are copied and updated.
    assert presented[0] is None
    partial = [changed for changed in presented[1:] if changed is not None]
    assert partial and frames[-1].damage is not None
    width = frames[-1].surface.get_width()
    assert all(rect.width <= width for changed in partial for rect in changed)
    assert any(rect.collidepoint(5 * frames[-1].geometry[2], 2 * frames[-1].geometry[3])
               for changed in partial for rect in changed)


def test_idle_viewer_neither_recomposes_nor_flips_an_unchanged_window(monkeypatch):
    pygame = pytest.importorskip("pygame")
    monkeypatch.setenv("SDL_VIDEODRIVER", "dummy")
    snapshot = TerminalSnapshot(
        cols=4,
        rows=2,
        cells=tuple(
            tuple(TerminalCell("A", (200, 200, 200), (0, 0, 0), 0) for _ in range(4))
            for _ in range(2)
        ),
        cursor_col=0,
        cursor_row=0,
        cursor_visible=False,
        alternate_screen=False,
    )
    screens = []

    class Client:
        def __init__(self, *args, **kwargs):
            pass

        def connect(self):
            pass

        def request(self, method, **params):
            if method == "claim_display":
                return {"status": "claimed", "claimed": True}
            if method == "display_cell_pixels":
                assert set(params) == {"cell_width", "cell_height"}
                return {"status": "selected", "selected": True}
            if method == "display_layout_metrics":
                assert (params["min_control_rows"], params["list_row_height"]) == (2, 1)
                return {"status": "selected", "selected": True}
            if method == "status":
                return {
                    "generation": 1,
                    "state": "idle",
                    "steps": 7,
                    "revision": 0,
                    "rich_terminal": {"display_required": False},
                }
            if method == "screen":
                screens.append(params)
                if len(screens) == 1:
                    return {
                        "changed": True,
                        "generation": 1,
                        "revision": 0,
                        "snapshot": snapshot_to_wire(snapshot),
                    }
                return {"changed": False, "generation": 1, "revision": 0}
            raise AssertionError(method)

        def close(self):
            pass

    compositions = []
    flips = []
    compose = session_viewer.compose_terminal_frame_result
    flip = pygame.display.flip

    def counting_compose(*args, **kwargs):
        compositions.append(True)
        return compose(*args, **kwargs)

    def counting_flip():
        flips.append(True)
        return flip()

    monkeypatch.setattr(session_viewer, "SessionClient", Client)
    monkeypatch.setattr(session_viewer, "compose_terminal_frame_result", counting_compose)
    monkeypatch.setattr(pygame.display, "flip", counting_flip)
    monkeypatch.setattr(
        sys, "argv", ["session_viewer.py", "--exit-after", "0.6", "--fps", "30"]
    )

    assert session_viewer.main() == 0
    # The loop kept polling at its frame rate, but the unchanged window was
    # composed and flipped once instead of once per iteration.
    assert len(screens) >= 5
    assert len(compositions) == 1
    assert len(flips) == 1


def test_console_appearance_reports_numeric_layout_metrics_on_claim(monkeypatch):
    from rich_terminal.appearance import CONSOLE_LAYOUT_METRICS

    pygame = pytest.importorskip("pygame")
    monkeypatch.setenv("SDL_VIDEODRIVER", "dummy")
    snapshot = TerminalSnapshot(
        cols=4,
        rows=2,
        cells=tuple(
            tuple(TerminalCell("A", (200, 200, 200), (0, 0, 0), 0) for _ in range(4))
            for _ in range(2)
        ),
        cursor_col=0,
        cursor_row=0,
        cursor_visible=False,
        alternate_screen=False,
    )
    reported = []

    class Client:
        def __init__(self, *args, **kwargs):
            pass

        def connect(self):
            pass

        def request(self, method, **params):
            if method == "claim_display":
                return {"status": "claimed", "claimed": True}
            if method == "display_cell_pixels":
                return {"status": "selected", "selected": True}
            if method == "display_layout_metrics":
                reported.append(params)
                return {"status": "selected", "selected": True}
            if method == "status":
                return {
                    "generation": 1,
                    "state": "idle",
                    "steps": 7,
                    "revision": 0,
                    "rich_terminal": {"display_required": False},
                }
            if method == "screen":
                return {
                    "changed": True,
                    "generation": 1,
                    "revision": 0,
                    "snapshot": snapshot_to_wire(snapshot),
                }
            raise AssertionError(method)

        def close(self):
            pass

    monkeypatch.setattr(session_viewer, "SessionClient", Client)
    monkeypatch.setattr(
        sys,
        "argv",
        ["session_viewer.py", "--appearance", "console", "--exit-after", "0.1", "--fps", "30"],
    )
    assert session_viewer.main() == 0
    assert reported == [{
        "min_control_rows": CONSOLE_LAYOUT_METRICS.min_control_rows,
        "list_row_height": CONSOLE_LAYOUT_METRICS.list_row_height,
        "pane_inset_left": CONSOLE_LAYOUT_METRICS.pane_inset_left,
        "pane_inset_top": CONSOLE_LAYOUT_METRICS.pane_inset_top,
        "pane_inset_right": CONSOLE_LAYOUT_METRICS.pane_inset_right,
        "pane_inset_bottom": CONSOLE_LAYOUT_METRICS.pane_inset_bottom,
        "pane_gap_cols": CONSOLE_LAYOUT_METRICS.pane_gap_cols,
        "pane_gap_rows": CONSOLE_LAYOUT_METRICS.pane_gap_rows,
    }]
