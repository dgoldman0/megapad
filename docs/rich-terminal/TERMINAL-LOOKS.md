<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Terminal looks

The shared-session viewer offers four appearances. Select one when
starting the viewer, for example `python session_viewer.py --appearance
flowing`. Reference is the default. Decision 42 in fantasy-engine's
`dev/PLAN.md` records the commitment to Reference, Print and Console.

| Appearance | Controls | List and tree rows | Visual cues |
|---|---|---|---|
| `reference` | 2 rows | 1 row | Dark surfaces, pale blue titles and tab rules, compact directories |
| `flowing` | 2 rows | 2 rows | Rounded controls, mint focus and more room between items |
| `print` | 2 rows | 2 rows | Paper, ink rules, outline icons and light type on blue selections |
| `console` | 2 rows | 2 rows | Coloured pane rails, spaced capitals and a matching taskbar dot for each app |

These are the layout sizes the viewer requests from a peer that supports
layout negotiation. A card in a transcript still takes the rows of its
fields. The viewer uses the UI typeface for short captions and prose.
Commands, mixed styles, wrapped lines and bidirectional text keep their
cell positions. The viewer fits menu entries and separators to the pane
and uses the painted rectangles to route clicks.

A look is the terminal's way of drawing one session. RETAINED-1 already
leaves representation to the selected renderer. A control's bounds "do not
prescribe fonts, menu metrics, popup direction, pixels, or hit boxes"
(`APT-1-RETAINED-1.md` Section 9.1), no font or colour crosses the wire
(`SEMANTIC-CONTENT-1.md`, Decision), the terminal names the grid's columns
and rows (`APT-1-WIRE.md` Sections 3 and 8), and input returns as events the
terminal derives from what the person did. One guest, one set of applets and
one complete CELL fallback therefore serve every look.

## Original panel designs

These studies include an on-screen keyboard and a two-column reading
view. They illustrate the panel designs. The live viewer still scrolls
documents by row and takes input from the host.

| Look | Drawn for | Mockups |
|---|---|---|
| Reference | any sink | none |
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
typefaces carry the SIL Open Font License. The live viewer discovers
local fonts in `rich_terminal/font_set.py` and can use fallback faces.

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

## What every look keeps

- The guest places every control's rectangle in cells, and CELL remains the
  complete fallback.
- Text areas and text grids keep each character in its cells.
- Input reaches the guest as the existing `KEY`, `TEXT`, `POINTER` and
  `CONTROL_EVENT` messages, bound to the acknowledged frame.
- Applets, UIDL documents and canonical widgets carry nothing that belongs
  to one look.

## Layout negotiation

`rich_terminal.appearance.get_appearance(name)` resolves the choice on
the host. With `RET_LAYOUT_METRICS`, the terminal supplies the minimum
control height, list row height, pane insets and gaps in cells. Desk
allocates the pane rectangles, and the widgets calculate how much fits.
Console requests room for its rail on the left. The same controls can
also render in a one-row layout from an older capture. The protocol
carries the sizes alone. See [the retained contract](APT-1-RETAINED-1.md)
and [Flowing](FLOWING-APPEARANCE.md).
