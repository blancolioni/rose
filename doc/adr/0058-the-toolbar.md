# 58. The toolbar: a strip of the display for small surfaces

- **Status:** Proposed
- **Date:** 2026-12-07
- **Related:** #1462 (this decision), project 54 (Display server), #1440 (dynamic process tables, which the implementation waits for), [ADR 0022](0022-display-server.md) (the display server, and its #585, #586, #1270 and #1330 amendments), [ADR 0051](0051-display-configuration.md) (display configuration, #705), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0018](0018-credentials-after-restore.md) (the lock after a restore), #1327 (the display's start script), #1461 (changing the resolution), #587 (display tests)
- **Amends:** [ADR 0022](0022-display-server.md), section 5 (the layout), and [ADR 0051](0051-display-configuration.md), section 2 (trellis's settings)

## Context

Trellis tiles the whole root surface (ADR 0022, section 5, as amended by #585). Its windows are the leaves of a tree of splits, and every new surface splits the focused tile in two. That suits terminals, which want as much room as they can get. It doesn't suit a clock or a status display: `dial` (#1330) takes half the screen to show a clock face.

A toolbar is the usual answer: a strip along one edge of the screen, the full width of the screen and a few dozen pixels high, holding small programs side by side. The windows share what is left.

What exists today:

- **Surfaces are separate from what runs on them.** `Display.Create_Surface` returns a surface with nothing running on it. Whoever asked for it gives it to a program: the console launches `window-terminal` on one (#586), and petal gives one to a command with the `Screens.Surface_Service` role (#1330).
- **Petal opens a command's surface through the session's opener.** The supervisor gives petal the console's `Window_Opener` for the `Window_Service` role. The console serves `Surface_Opener` on the same object, so petal calls `Open_Surface` on the cap it already holds.
- **Limits:** trellis has at most 64 surfaces (`Trellis_Layout.Max_Windows`), the console's own among them, and the console gives a session at most 64 windows (both were 8 before #1479).
- **Trellis reads its settings at start** (ADR 0051, section 2), from a `Common.Tree` that the console passes at each Ctrl+Alt+D.
- **Trellis's state survives a takeover** (ADR 0032): it writes its layout to the handover stream, with a format number, and reads every older format.
- **Interfaces can only be extended or retired** since 0.4.1, so `Display` and `Surface_Opener` can't gain an operation.

## Decision

### 1. A strip along one edge, only while it holds something

- **The toolbar is a strip of the root,** the root's full width, along its top or bottom edge. The tiles share the rest of the root, with a gutter of 4 pixels between them and the strip.
- **It exists only while it holds a surface.** With none, the tiles have the whole root, as now. The first toolbar surface takes the strip from the tiles, and the last one gives it back. Each time, every tile is resized, and its client gets a Size event, as when a divider moves.
- **Its edge and height are settings** (section 5).
- **Where the strip has no surface, the background shows,** as it does in the gutters.

### 2. Surfaces are packed from the left and from the right

- **A toolbar surface is placed at the left or the right end,** as its requester chooses. Surfaces placed at the left are packed from the left edge rightwards, in the order they were created. Those placed at the right are packed from the right edge leftwards. A gutter of 4 pixels separates neighbours.
- **A toolbar surface is the strip's height, and the width asked for.** If the strip hasn't room for that width, between what is already placed at each end, the request is refused. A width of 0 is refused too. A surface is never narrowed to fit.
- **When a toolbar surface is released, the others at its end close up.** They keep their sizes, so their clients get no Size event.
- **Toolbar surfaces count towards trellis's 64 surfaces,** as tiles do. The layout tree holds only the tiles. The toolbar is two ordered lists of windows, one for each end.

### 3. Input

- **The pointer works on a toolbar surface as on a tile.** A button going down over it gives it the focus and grabs the pointer until every button is up, and it gets the pointer's and the wheel's events in its own pixels.
- **Only the pointer gives a toolbar surface the focus.** Ctrl+Alt with an arrow moves the focus among the tiles, and skips the toolbar, so the keyboard alone always reaches the windows. Once a toolbar surface has the focus, keys go to it, and Ctrl+Alt+W asks its client to close it.
- **A new toolbar surface doesn't take the focus,** unlike a new tile. A clock opening shouldn't take the keys from the terminal being typed in.
- **The tile chords don't apply to the toolbar.** Ctrl+Alt+H, V, `[`, `]` and the swaps act only on tiles, and the strip has no divider to drag.

### 4. Lock, checkpoint and takeover

- **While the display is locked (ADR 0018, section 5), the toolbar isn't shown,** like every surface but the lock surface. The strip shows the background, and its surfaces get no input.
- **A checkpoint saves the toolbar** with trellis's other memory, and a restore brings it back, as it does the tiles.
- **The handover stream gains the toolbar,** with a new format number. A trellis that takes over from one with an older format starts with an empty toolbar.

### 5. Settings

ADR 0051, section 2's table gains two leaves:

| Path | Value | When missing |
|---|---|---|
| `toolbar/edge` | `top` or `bottom` | `top` |
| `toolbar/height` | pixels, from 16 to a quarter of the root's height | 32 |

- **The installed defaults go in `//library/display/settings`** (ADR 0051, section 4), as `toolbar/edge` with `top` and `toolbar/height` with `32`.
- **A bad leaf takes its default,** as the background's leaves do.
- **They take effect when trellis starts,** at the next Ctrl+Alt+D, as the background does. A user's own values come with #1326's overrides.

### 6. Asking for a toolbar surface

Trellis and the console each serve a new interface, which extends the one they serve now:

```ada
interface Screens.Toolbar_Display : Screens.Display is
   type Toolbar_End is (Left, Right);
   function Create_Toolbar_Surface
     (Width : Word;
      At_End : Toolbar_End)
      return interface Screens.Surface;
   --  A new surface in the toolbar, Width pixels wide and the toolbar's
   --  height, at the left or right end. Fails if the toolbar hasn't room
   --  for Width, if Width is 0, or if the server has no room for another
   --  surface.
end Screens.Toolbar_Display;

interface Screens.Toolbar_Opener : Screens.Surface_Opener is
   function Open_Toolbar_Surface
     (Width  : Word;
      At_End : Screens.Toolbar_Display.Toolbar_End)
      return interface Screens.Surface;
   --  As Open_Surface, but in the toolbar. It fails as Open_Surface does,
   --  and as Create_Toolbar_Surface does.
end Screens.Toolbar_Opener;
```

- **The console serves `Toolbar_Opener` on the session's opener object,** so the cap that petal already holds for `Window_Service` is one, and the rescind at sign-out ends it with the others (#1270). A toolbar surface counts towards the session's 64 windows.
- **Petal uses the descendant interface,** as it uses `Surface_Opener` now. No new role is needed.

### 7. Putting a program in the toolbar: petal's `toolbar`

Getting the surface and running a program on it are separate steps. Trellis and the console only give out surfaces, and petal decides what runs on each. So any command that draws can run in the toolbar, without knowing it.

- **`toolbar END WIDTH COMMAND [ARGUMENT]...` is a petal built-in,** which runs COMMAND as petal would, except that its `Surface_Service` role gets a toolbar surface, WIDTH pixels wide, at END (`left` or `right`), in place of a tile:

  ```
  petal> toolbar right 48 dial &clock
  ```

- **It is a prefix, as `sudo` is.** A job name, redirections and the rest of the line work as they do without it. In a pipeline, it applies to the command it precedes.
- **Petal releases the surface when the command ends,** as it does a tile (#1330), so a toolbar program that crashes leaves no gap.
- **It fails** if COMMAND has no `Surface_Service` role ("toolbar: dial draws on no surface"), if the console has no display server, or if the toolbar hasn't room.
- **The display's start script uses it** (ADR 0051, section 6; #1327). A line such as `toolbar right 48 dial &clock` there puts the clock in the toolbar at each sign-in.

### 8. Dial is the first toolbar program

- **`dial` runs in the toolbar unchanged.** It sizes its face from `Get_Size`, so on a 48 by 32 surface it draws a face 21 pixels across, centred.
- **test-screen checks it** (#587): `toolbar right 48 dial &clock`, then the dial face's colour is counted inside the strip and not outside it. The background now shows across the rest of the strip too, which is also where #705's deferred pixel check can look.

## Consequences

- **Small programs no longer take a tile.** A clock, a battery or network display, or a launcher can sit in a strip at one edge, while the terminals keep the rest.
- **The tiles lose the strip's height while it is in use,** 36 pixels by default, with its gutter.
- **Toolbar programs need nothing new.** Any command with `Surface_Service` can run there, and one written for the toolbar should draw well at its height.
- **Trellis's layout has a second part,** with its own arithmetic and host tests, beside the tree.
- **The keyboard alone can't reach a toolbar surface.** Nothing in the toolbar needs keys yet. If something does, a chord to focus the toolbar can be added.

## Alternatives considered

- **A role that says "toolbar".** A `Screens.Toolbar_Service` role, with the end and width in the command's metadata, would tie a program to one placement: `dial` would need a second command to run in a tile. Placement belongs to whoever runs the program, not to the program.
- **A toolbar list in the display's settings.** Trellis would launch the programs it names. ADR 0051, section 6, rejected this for the start script: trellis can't give a program the user's caps, and every window belongs to a session.
- **A flag or an argument on `Create_Surface`.** The interface is frozen. A descendant interface also says what a server can do: a holder of a `Toolbar_Display` knows it has a toolbar, where a flag would be found out only when a call failed.
- **A nested trellis as the toolbar.** A program could take a strip-shaped surface and run a second trellis on it, laid out in a row. Nesting works (ADR 0022, section 1), but trellis's layout fills its root with tiles rather than packing fixed widths from each end, and the toolbar's surfaces would be two hops from the console.
- **Always reserving the strip.** The tiles would never change size because of it, but an empty strip would waste the space on every display that doesn't use it.
- **Keyboard focus for the toolbar.** A chord could move the focus into the strip. Nothing there takes keys yet, so this waits until something does.

## Open questions

- **Changing a toolbar surface's width.** A program whose content grows, such as a clock that shows the date, would need a way to ask. A `Set_Width` on a descendant of `Surface` could come later.
- **Moving a surface between the toolbar and the tiles,** or along the toolbar. Today a program is placed when its surface is created.
- **More than one toolbar,** or one along a side edge.
- **The resolution changing under it** (#1461). The strip's width follows the root's, and its surfaces at the right end would move.

## Implementation

1. The strip's arithmetic in `Trellis_Layout`: the tiles' area with and without the strip, and the packing from each end, with host tests in `make test-surfaces`.
2. Trellis: `Screens.Toolbar_Display`, the strip's drawing, input and lock, the two settings and their library defaults, and a new handover format.
3. The console: `Screens.Toolbar_Opener` on the session's opener object.
4. Petal: the `toolbar` built-in, with the book's petal chapter.
5. test-screen: dial in the toolbar (section 8), and the book's display chapter.
