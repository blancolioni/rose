# 58. The toolbar: a strip of the display for small surfaces

- **Status:** Accepted
- **Date:** 2026-12-07, revised 2026-12-17 before acceptance, for ADR 0059's workspaces and ADR 0065's scripts
- **Related:** #1462 (this decision), project 54 (Display server), #1440 (dynamic process tables, which the implementation waited for), [ADR 0022](0022-display-server.md) (the display server, and its #586, #1270, #1330 and #1479 amendments), [ADR 0059](0059-scripted-layouts.md) (trellis's workspaces, layouts and keys), [ADR 0065](0065-trellis-scripts-in-haskell.md) (the scripts in Haskell), [ADR 0051](0051-display-configuration.md) (display configuration, #705), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0018](0018-credentials-after-restore.md) (the lock after a restore), #1327 (the display's start script), #1461 (changing the resolution), #587 (display tests)
- **Amends:** [ADR 0022](0022-display-server.md), section 5 (the layout), [ADR 0051](0051-display-configuration.md), section 2 (trellis's settings), and [ADR 0059](0059-scripted-layouts.md), section 3 (a layout's area) and section 4 (which surface an action acts on)

## Context

Trellis tiles the whole root surface. Its windows are on nine workspaces (ADR 0059, section 1), and the shown workspace's layout, a script, places its windows across the root (ADR 0059, section 3, and ADR 0065). That suits terminals, which want as much room as they can get. It doesn't suit a clock or a status display: `dial` (#1330) gets a tile as large as a terminal's to show a clock face.

A toolbar is the usual answer: a strip along one edge of the screen, the full width of the screen and a few dozen pixels high, holding small programs side by side. The windows share what is left.

What exists today:

- **Surfaces are separate from what runs on them.** `Display.Create_Surface` returns a surface with nothing running on it. Whoever asked for it gives it to a program: the console launches `window-terminal` on one (#586), and petal gives one to a command with the `Screens.Surface_Service` role (#1330).
- **Petal opens a command's surface through the session's opener.** The supervisor gives petal the console's `Window_Opener` for the `Window_Service` role. The console serves `Surface_Opener` on the same object, so petal calls `Open_Surface` on the cap it already holds.
- **Limits:** trellis has at most 64 surfaces (`Trellis_Layout.Max_Windows`), the console's own among them, and the console gives a session at most 64 windows (#1479).
- **Keys are the scripts'.** Trellis calls the key script's `onKey` for each chord, and it answers with actions on the shown workspace: move the focus, swap, change the layout, close (ADR 0059, section 4).
- **Trellis reads its settings at start,** from the `Common.Tree` it is started with (ADR 0051, section 2), and again at each `reload` (ADR 0059, section 6).
- **Trellis's state survives a takeover** (ADR 0032): it writes its workspaces to the handover stream, with a format number (7 since #1479), and reads every older format.

## Decision

### 1. A strip along one edge, only while it holds something

- **The toolbar is a strip of the root,** the root's full width, along its top or bottom edge. The tiles share the rest of the root, with a gutter of 4 pixels between them and the strip.
- **It exists only while it holds a surface.** With none, the tiles have the whole root, as now. The first toolbar surface takes the strip from the tiles, and the last one gives it back. Each time, the shown workspace is laid out again in its new area, and a client whose window changes size gets a Size event, as when the layout changes.
- **Its edge and height are settings** (section 5).
- **Where the strip has no surface, the background shows,** as it does in the gutters.

### 2. Surfaces are packed from the left and from the right

- **A toolbar surface is placed at the left or the right end,** as its requester chooses. Surfaces placed at the left are packed from the left edge rightwards, in the order they were created. Those placed at the right are packed from the right edge leftwards. A gutter of 4 pixels separates neighbours.
- **A toolbar surface is the strip's height, and the width asked for.** If the strip hasn't room for that width, between what is already placed at each end, the request is refused. A width of 0 is refused too. A surface is never narrowed to fit.
- **When a toolbar surface is released, the others at its end close up.** They keep their sizes, so their clients get no Size event.
- **Toolbar surfaces are on no workspace.** They are shown whichever workspace is, and the scripts don't see them: a layout's windows, and the counts and the focus that `Trellis.Host` gives, are the workspace's only. The toolbar is two ordered lists of windows, one for each end.
- **Toolbar surfaces count towards trellis's 64 surfaces,** as tiles do.

### 3. Input

- **The pointer works on a toolbar surface as on a tile.** A button going down over it gives it the keys and grabs the pointer until every button is up, and it gets the pointer's and the wheel's events in its own pixels.
- **Only the pointer gives a toolbar surface the keys.** The shown workspace keeps its own focused window meanwhile, which gets a Focus event saying it has lost the focus, as it would to another tile.
- **The actions act on the workspace, except `close`** (ADR 0059, section 4):
  - `focus-next`, `focus-previous`, `focus-master` and `view` move the focus as they do now, and give the keys back to the shown workspace's focused window;
  - the swaps, `shift-to`, the layout and parameter actions act on the workspace's focused window and its order, and the keys stay where they are;
  - `close` asks the client of the surface that has the keys to close it, so a toolbar surface with the keys is closed by the same chord as a tile;
  - `pass` gives the key to the surface that has the keys.
- **A new toolbar surface doesn't take the keys,** unlike a new tile. A clock opening shouldn't take the keys from the terminal being typed in. A new tile takes them, as now, from a toolbar surface too.
- **When a toolbar surface with the keys is released,** they go back to the shown workspace's focused window.
- **The strip has no divider to drag,** and there is no chord that moves the keys into the toolbar (see the alternatives).

### 4. Lock, checkpoint and takeover

- **While the display is locked (ADR 0018, section 5), the toolbar isn't shown,** like every surface but the lock surface. The strip shows the background, and its surfaces get no input. The tiles' area doesn't change: the lock surface's workspace is laid out as it would be with the strip there.
- **A checkpoint saves the toolbar** with trellis's other memory, and a restore brings it back, as it does the workspaces.
- **The handover stream gains the toolbar,** with format 8: each end's windows in order, with their widths, and which surface has the keys. A trellis that takes over from formats 1 to 7 starts with an empty toolbar.

### 5. Settings

ADR 0051, section 2's table gains two leaves:

| Path | Value | When missing |
|---|---|---|
| `toolbar/edge` | `top` or `bottom` | `top` |
| `toolbar/height` | pixels, from 16 to a quarter of the root's height | 32 |

- **The installed defaults go in `//library/display/settings`** (ADR 0051, section 4), as `toolbar/edge` with `top` and `toolbar/height` with `32`.
- **A bad leaf takes its default,** as the background's leaves do.
- **They take effect when trellis starts, and at each `reload`** (ADR 0059, section 6), as the background does. A user's own values come with #1326's overrides.
- **A `reload` that changes them moves the strip at once.** Each toolbar surface keeps its end, its order and its width, and takes the new height; its client gets a Size event if the height changed. The shown workspace is laid out again in its new area.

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

- **Trellis's `Served` argument becomes a `Toolbar_Display`.** A display server that has no toolbar, such as a nested one written later, still serves `Display`, and whoever holds it can tell from the interface.
- **The console serves `Toolbar_Opener` on the session's opener object,** so the cap that petal already holds for `Window_Service` is one, and the rescind at sign-out ends it with the others (#1270). A toolbar surface counts towards the session's 64 windows. If the console's display has no toolbar, `Open_Toolbar_Surface` fails.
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
- **Layout and key scripts need nothing new.** A layout is given a smaller area, and the key bindings' actions keep their meanings.
- **Trellis's layout has a second part,** with its own arithmetic and host tests, beside the workspaces.
- **The keyboard alone can't reach a toolbar surface.** Nothing in the toolbar needs keys yet. If something does, an action to give it the keys can be added (see the alternatives).

## Alternatives considered

- **A role that says "toolbar".** A `Screens.Toolbar_Service` role, with the end and width in the command's metadata, would tie a program to one placement: `dial` would need a second command to run in a tile. Placement belongs to whoever runs the program, not to the program.
- **A toolbar list in the display's settings.** Trellis would launch the programs it names. ADR 0051, section 6, rejected this for the start script: trellis can't give a program the user's caps, and every window belongs to a session.
- **A flag or an argument on `Create_Surface`.** `Display` hasn't been released in 0.5.0's form, so it could still change. But a descendant interface says what a server can do: a holder of a `Toolbar_Display` knows it has a toolbar, where a flag would be found out only when a call failed.
- **Toolbar surfaces on a workspace of their own,** placed by a layout script. The scripts would have to tell toolbar surfaces from tiles, and every layout would have to leave room for them. Packing fixed widths from each end is simple arithmetic that the core can do once.
- **A nested trellis as the toolbar.** A program could take a strip-shaped surface and run a second trellis on it, laid out in a row. Nesting works (ADR 0022, section 1), but trellis's layouts fill their area with tiles rather than packing fixed widths from each end, and the toolbar's surfaces would be two hops from the console.
- **Always reserving the strip.** The tiles would never change size because of it, but an empty strip would waste the space on every display that doesn't use it.
- **Keys for the toolbar from the keyboard.** A `focus-toolbar` action could give the keys to the toolbar's surfaces in turn. Nothing there takes keys yet, so this waits until something does.
- **Settings that take effect only when trellis starts.** A `reload` that left the strip as it was would need a takeover to show a new height, and a `reload` is how a user tries a setting.

## Open questions

- **Changing a toolbar surface's width.** A program whose content grows, such as a clock that shows the date, would need a way to ask. A `Set_Width` on a descendant of `Surface` could come later.
- **Moving a surface between the toolbar and the tiles,** or along the toolbar. Today a program is placed when its surface is created.
- **More than one toolbar,** or one along a side edge.
- **The resolution changing under it** (#1461). The strip's width follows the root's, and its surfaces at the right end would move. A narrower root might no longer hold them all.

## Implementation

1. The strip's arithmetic in `Trellis_Layout`: the tiles' area with and without the strip, and the packing from each end, with host tests in `make test-surfaces`.
2. Trellis: `Screens.Toolbar_Display`, the strip's drawing, input and lock, the two settings with their library defaults and `reload`, and handover format 8.
3. The console: `Screens.Toolbar_Opener` on the session's opener object.
4. Petal: the `toolbar` built-in, with the book's petal chapter.
5. test-screen: dial in the toolbar (section 8), and the book's display chapter.
