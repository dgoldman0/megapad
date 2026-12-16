<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Terminal looks

Status: decided 2026-12-04, not yet built. By the second release at the
latest, a person using the rich terminal chooses among three looks: the base
look the reference renderer draws today, a print look and a console look. The
release plan records the commitment (fantasy-engine `dev/PLAN.md`, decision
42). This document holds the two new designs, their mockups, and what each
needs from the terminal, from the APT-1 contracts and from Akashic's Desk.

A look is the terminal's way of drawing one session. RETAINED-1 already
leaves representation to the selected renderer. A control's bounds "do not
prescribe fonts, menu metrics, popup direction, pixels, or hit boxes"
(`APT-1-RETAINED-1.md` Section 9.1), no font or colour crosses the wire
(`SEMANTIC-CONTENT-1.md`, Decision), the terminal names the grid's columns
and rows (`APT-1-WIRE.md` Sections 3 and 8), and input returns as events the
terminal derives from what the person did. One guest, one set of applets and
one complete CELL fallback therefore serve every look.

## The three looks

| Look | Drawn for | Mockups |
|---|---|---|
| Base | any sink; the reference renderer's look today | none |
| Print | a touch, colour e-paper panel | [`looks/print-desk.html`](looks/print-desk.html), [`print-reading.html`](looks/print-reading.html), [`print-typing.html`](looks/print-typing.html), [`print-files-menu.html`](looks/print-files-menu.html) |
| Console | a lit colour panel | [`looks/console-desk.html`](looks/console-desk.html), [`console-files-menu.html`](looks/console-files-menu.html), [`console-typing.html`](looks/console-typing.html) |

Each mockup is a web page that draws a screen of 108 by 40 cells, each 12 by
24 pixels, which is about 2.5 by 5 mm on a panel of about 13 inches. That
size is a drawing assumption, and no panel has been chosen. The pages show
Desk with Pad, Files and Daybook, typing with an on-screen keyboard, Files
with its View menu open and, for the print look, a document being read. The
app names, the menus and the View menu's items are the real ones. The file
names, notes and calendar entries are samples. Each page loads its typefaces
from Google Fonts and falls back to system faces without a network. The
typefaces carry the SIL Open Font License, and the terminal's own choice of
faces is settled when the looks are built.

### Print look

- **Paper and ink.** Light grey paper (`#E7E7E2`) and near-black ink
  (`#191919`), with one blue (`#23538F`) for selection and links and one
  orange (`#B4571E`) for today and for warnings. The look has no shadows,
  gradients or animation, which leave ghost marks on e-paper.
- **Type.** A humanist sans for every label (IBM Plex Sans in the mockups),
  a reading serif for documents and the calendar's month (Literata), and the
  monospace face on the cell grid for editor text (IBM Plex Mono).
- **Chrome.** Each app's name stands in an ink block at the start of its
  menu row, menus are plain labels, a thick ink bar marks the selected tab,
  and ink rules two pixels wide separate the apps.
- **Lists.** A row holds two lines, the name above its kind and date, with
  an outline icon for the kind. The selected row is filled blue.
- **Feedback.** A pressed control turns ink-black at once, drawn by the
  terminal before the guest answers. The same inversion marks the active
  task and the label of an open menu.
- **Menus.** A sheet with rows 56 pixels tall, a check mark beside a checked
  item, and shortcuts in small monospace.
- **Keyboard.** The terminal's own, with outlined keys and a row of the
  symbols Forth uses. The guest receives `KEY` and `TEXT` input and a
  `RESIZE` for the rows the keyboard takes.
- **Reading.** A document flows in the serif face in two columns with
  headings larger than the body, contents entries as links, and page buttons
  in place of a scroll bar.

### Console look

- **Ground.** A blue-black ground (`#06090F`), light text (`#DCE5EF`) and a
  dimmer grey (`#8491A3`) for secondary labels.
- **One hue per app.** Cyan, amber and violet in the mockups, with coral and
  mint for further tasks. The terminal gives each pane a hue from a fixed
  sequence by the pane's identity and reads no app name.
- **Frame.** One line per app: a rail eight pixels wide down the left tapers
  through a 48-pixel curve into a two-pixel line across the top, which ends
  in a short cap. Lower down, the rail breaks into segments and a dot. In a
  tall pane a second curve at the bottom leads into the status line.
- **Menus.** Spaced text in the top row. An open menu is a floating rounded
  panel outlined in the app's hue.
- **Controls.** Tabs, keys, dock entries and page buttons are outlined
  capsules. Only the active one is filled with the hue, with a soft glow.
- **Lettering.** Light, widely spaced capitals for titles and labels (Exo 2
  in the mockups), mixed case for names and content, and the monospace face
  on the cell grid.
- **Dock.** The taskbar is a floating row of capsules, each with its app's
  dot, beside the time in large light numerals.
- **Panel.** The dark ground suits a lit panel. On e-paper, large dark areas
  ghost more and colours look duller, and a light-ground variant is
  undecided.

## Selecting a look

`rich_terminal.appearance.get_appearance(name)` and the viewer's
`--appearance` option select an appearance today, with `reference` as the
default. Proposed: the two looks become appearances named `print` and
`console` beside `reference`, and the person's choice is a setting the
terminal keeps. No look name crosses the wire. The guest learns only the
layout needs below, each as a number, so a terminal can carry further looks
without a change to the guest.

## What every look keeps

- The guest places every control's rectangle in cells, and CELL remains the
  complete fallback.
- Text areas and text grids keep each character in its cells.
- Input reaches the guest as the existing `KEY`, `TEXT`, `POINTER` and
  `CONTROL_EVENT` messages, bound to the acknowledged frame.
- Applets, UIDL documents and canonical widgets carry nothing that belongs
  to one look.

## What the looks need beyond today's contract

On today's contract a look already chooses typefaces and colours, the
drawing of every control inside its rectangle, the geometry of menus and
popups, hit boxes, the meaning of gestures, press feedback and the on-screen
keyboard. Four needs go further. Each is proposed as an optional capability
negotiated like the existing `RET_CAPS` features (`APT-1-RETAINED-1.md`
Section 4.1), so a terminal or guest without it behaves as today. The exact
records go into `APT-1-RETAINED-1.md` and `SEMANTIC-CONTENT-1.md` before any
is switched on. Akashic's side is producer work in Desk and the canonical
widgets, below the applet layer.

| Need | Looks | Today | Proposed |
|---|---|---|---|
| Touch size | print, console | The guest places taskbar entries, tab rows, buttons and fields one row tall. | The terminal states its smallest comfortable control in cells, and Desk and the widgets give touched controls that size. The mockups use two rows, about 10 mm. |
| List row height | print | An item view shows one item per row, and the client sets how many items its viewport holds. | The terminal states the rows one item takes, and the viewport holds what fits. |
| Flowed documents | print | The renderer breaks a document's lines in cells, on rows the client also finds, and a heading keeps the body's size. | The terminal breaks the lines and sets the sizes, and the client scrolls by block. CELL keeps today's rows. |
| Room around a pane | console | Desk separates apps by a divider one cell wide. `PANE` already carries an outer and a content rectangle (Section 11.10). | The terminal states the room its frame takes, and Desk leaves it. The mockups use three cells at a pane's left and wider gaps between panes. |

Flowed documents is the largest of the four, because the client owns
scrolling row by row today.

## The flowing appearance

[`FLOWING-APPEARANCE.md`](FLOWING-APPEARANCE.md) documents an earlier opt-in
appearance, `flowing`, which rounds the base look's controls inside the same
geometry. It is not one of the three looks.
