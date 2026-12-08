# 59. Trellis's layouts, keys and status are HAC scripts

- **Status:** Proposed
- **Date:** 2026-12-07
- **Related:** #1472 (this decision), project 54 (Display server), #1332 (the `hac` command), #1429 (HAC's growable stack), [ADR 0022](0022-display-server.md) (the display server, and its #585 and #705 amendments), [ADR 0051](0051-display-configuration.md) (display configuration), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0018](0018-credentials-after-restore.md) (the lock after a restore), [ADR 0006](0006-signals.md) (signals), #1440 (dynamic process tables), #586 (Ctrl+Alt+Return), #1470 (always on the display)
- **Amends:** [ADR 0022](0022-display-server.md), section 5 (the layout), and [ADR 0058](0058-the-toolbar.md), section 3 (input)

## Context

Trellis's layout is fixed in its code. The windows are the leaves of a tree of splits (ADR 0022, section 5, as amended by #585), the chords that move them are a `case` in `Take_Chord`, and the only way to change either is to build a new trellis and take over from the running one. The toolbar (ADR 0058) gives small programs a strip of the screen, but nothing tells them what the display is doing: which windows there are, or how they are laid out.

xmonad, a tiling window manager for X, splits the same work differently:

- **A small core keeps the state.** Its workspaces each hold an ordered list of windows, one of them focused, and a layout. The core does nothing on its own initiative.
- **Everything else is the user's configuration,** a program. A layout is a function from a rectangle and a list of windows to a rectangle for each window. Key bindings are a table of actions on the state. A `logHook` runs after every change and formats the state as text.
- **The bar is a separate program,** such as xmobar. The window manager reserves its space and sends it the formatted text. The bar draws it, adds its own widgets (a clock, a battery), and turns clicks into actions.

HAC, the HAC Ada Compiler, now runs on Rose (#1332). It is a compiler and a virtual machine written in Ada, built to be embedded:

- **The host gives a script procedures to call.** A script declares `procedure Place (Index, X, Y, W, H : Integer) with Import => True;`, and the host registers an Ada procedure under that name (`HAC_Sys.Interfacing.Register`). Imported functions work the same way. A registration can carry a context, so one host procedure serves several scripts without global data.
- **Only scalars and strings cross the boundary:** integers, floats, enumerations and strings. A record or an array can't.
- **The host runs a script's main procedure,** start to finish. It can't call one of the script's other subprograms.
- **Source can come from a stream** (`Builder.Set_Main_Source_Stream`), and the host keeps the compiled code (`Build_Data`) to run as often as it likes.
- **The host supplies the script's I/O.** `Interpret` is generic in `Put`, `Get` and the rest, so a script's `Put` can go wherever the host says.
- **The host can stop a running script.** `Interpret` calls the host's `Feedback` procedure once every 128 instructions, and stops the script if `Feedback` sets `User_Abort`.
- **A script can't handle an exception.** An error ends it, with a message the host can read.

Other facts this decision rests on:

- **Trellis has at most 8 surfaces** (`Trellis_Layout.Max_Windows`), until the process tables grow (#1440).
- **Surfaces have no titles.** A surface is pixels and input (ADR 0022, section 7), with nothing that names it.
- **Ctrl+Alt+Return asks the console for a new terminal** (#586): trellis invokes the signal cap the console gave with `Notify_Requests`.
- **Trellis never calls a client.** Calls go down, from a client to trellis to the root, and signals come up (#583), so a client that is calling trellis can't deadlock with it.
- **Interfaces can only be extended or retired** since 0.4.1.

## Decision

### 1. A core in Ada, policy in scripts

Trellis keeps what it does now, in Ada: surfaces, damage, the background, the pointer and cursor, the keyboard, focus, the lock, the toolbar strip and its packing (ADR 0058, sections 1 and 2), checkpoints and takeover. Its layout changes to xmonad's model:

- **The display has 9 workspaces,** numbered 1 to 9, and shows one at a time.
- **Each workspace holds an ordered list of its windows,** one of them focused if there are any. The first is the *master*. Each workspace also has a layout, named, and a set of parameters: named integers, such as `ratio`.
- **A new surface goes on the shown workspace,** in front of the focused window, and takes the focus. The toolbar's surfaces are not on any workspace.
- **A window on a hidden workspace keeps its surface.** It isn't drawn, it gets no pointer events, and it loses the focus if it had it. Its client may go on drawing. When its workspace is shown again, trellis copies its whole surface to the root.
- **The split tree goes.** So do its chords (Ctrl+Alt+H, V, `[`, `]`) and divider dragging.

Three kinds of script decide the rest. Each is a HAC main procedure:

- **A layout** places the shown workspace's windows (section 3).
- **The key script** turns a chord into actions (section 4).
- **The status script** formats the state as text for a bar (section 5).

### 2. A script runs once per event

- **Trellis compiles each script once** and keeps the compiled code. It runs the script's main procedure each time the script is needed.
- **A script's own variables last for one run.** What must outlast a run is the core's: a workspace's layout and parameters. So everything a checkpoint or a takeover must keep is in trellis's Ada data.
- **A script reads the state through imported functions and acts through imported procedures,** registered with HAC's context, so that every run sees one trellis's state. Positions in a workspace's list name its windows, counting from 1 at the master.
- **A script's actions take effect when it ends,** all together, and only if it ends without an error. A script that fails part-way changes nothing.
- **A script has a budget of instructions.** Trellis's `Feedback` counts its calls, each 128 instructions, and aborts the script at the budget. The default budget is 1,000,000 instructions, and the setting `scripts/budget` changes it (section 7). Counting instructions, not time, means trellis needs no clock for it, and a script uses the same budget on the host and in a test.
- **`Put` from a layout or the key script goes to trellis's standard output,** for debugging. From the status script, it is the status text (section 5).

Every script can call these:

| Name | Kind | What it gives or does |
|---|---|---|
| `Workspace` | function | the shown workspace, 1 to 9 |
| `Count` | function | how many windows the shown workspace has |
| `Count_Of (W)` | function | how many windows workspace W has |
| `Focused` | function | the position of the focused window, or 0 |
| `Layout_Name` | function | the shown workspace's layout |
| `Parameter (Name, Default)` | function | the shown workspace's parameter Name, or Default if it has none |

### 3. Layouts

A layout is a script named after it, such as `tall`. Trellis runs the shown workspace's layout whenever anything it could depend on changes: a window comes or goes, the focus moves, the order changes, a parameter changes, the workspace or its layout changes, or the area changes (the toolbar strip appears or goes).

- **It reads the area** with `Area_X`, `Area_Y`, `Area_Width` and `Area_Height`: the root without the toolbar strip and its gutter.
- **It places windows** with `Place (Index, X, Y, Width, Height)`, in the root's pixels.
- **Gutters are the layout's.** Trellis adds none, and the background shows wherever no window is. The installed layouts leave 4 pixels, as now.
- **A window it doesn't place isn't shown,** as on a hidden workspace. A `full` layout places only the focused window.
- **A layout's places are checked.** Each must be inside the area, at least 32 pixels each way, and no two may overlap. A window placed twice, or a place that fails a check, is an error (section 6). Windows still never overlap, so the root's buffer is still the composed screen (ADR 0022, section 5).
- **A client gets a Size event only when its size changes.** A window that only moves is redrawn where it now is.

A layout is short. `tall`, with the master on the left:

```ada
with HAT;
procedure Tall is
   function Count return Integer with Import => True;
   function Area_X return Integer with Import => True;
   function Area_Y return Integer with Import => True;
   function Area_Width return Integer with Import => True;
   function Area_Height return Integer with Import => True;
   function Parameter (Name : String; Default : Integer) return Integer
     with Import => True;
   procedure Place (Index, X, Y, Width, Height : Integer)
     with Import => True;

   Gutter : constant Integer := 4;
   Master : constant Integer :=
     (Area_Width - Gutter) * Parameter ("ratio", 50) / 100;
   Each   : Integer;
begin
   if Count = 1 then
      Place (1, Area_X, Area_Y, Area_Width, Area_Height);
   elsif Count > 1 then
      Place (1, Area_X, Area_Y, Master, Area_Height);
      Each := (Area_Height - (Count - 2) * Gutter) / (Count - 1);
      for I in 2 .. Count loop
         Place (I, Area_X + Master + Gutter,
                Area_Y + (I - 2) * (Each + Gutter),
                Area_Width - Master - Gutter, Each);
      end loop;
   end if;
end Tall;
```

### 4. Keys

The reserved chord stays Control and Alt (ADR 0022, section 5). Trellis runs the key script on each key pressed with both, with its code and modifiers from `Key` and `Modifiers` (as `Rose.Keys` gives them). The script answers with actions:

| Action | What it does |
|---|---|
| `Focus_Next`, `Focus_Previous`, `Focus_Master` | move the focus in the shown workspace's order |
| `Swap_Next`, `Swap_Previous`, `Swap_Master` | move the focused window in that order |
| `View (W)` | show workspace W |
| `Shift_To (W)` | move the focused window to workspace W |
| `Next_Layout`, `Set_Layout (Name)` | change the shown workspace's layout |
| `Set_Parameter (Name, Value)`, `Adjust (Name, By)` | change one of its parameters |
| `Close` | ask the focused window's client to close it (a Close event, as now) |
| `New_Terminal` | ask the console for a terminal, as Ctrl+Alt+Return does now |
| `Reload` | read the settings again, the background's among them, and compile every script (section 6) |
| `Pass` | give the key to the focused window, as if it were no chord |

- **A chord the script does nothing with goes to the focused window.** `Pass` says so explicitly.
- **No chord is reserved for anything but the script.** Ctrl+Alt+D, which the console takes now, is retired with the console always on the display (#1470), and is an ordinary key here.
- **The pointer stays the core's.** A button going down over a window gives it the focus, and over a toolbar surface, as ADR 0058, section 3 says. There is no divider to drag.
- **While the display is locked, the key script doesn't run,** and no action applies (ADR 0018, section 5).

The installed key script binds:

| Ctrl+Alt with | Action |
|---|---|
| Down, Up | `Focus_Next`, `Focus_Previous` |
| Shift and Down, Up | `Swap_Next`, `Swap_Previous` |
| Return | `New_Terminal` |
| Shift and Return | `Swap_Master` |
| Space | `Next_Layout` |
| `[`, `]` | `Adjust ("ratio", -5)`, `Adjust ("ratio", 5)` |
| 1 to 9 | `View` |
| Shift and 1 to 9 | `Shift_To` |
| W | `Close` |
| Q | `Reload` |

### 5. Status, and the bar

The status script is xmonad's `logHook`. Trellis runs it after anything that changes what `Workspace`, `Count_Of`, `Focused` or `Layout_Name` give, and what it `Put`s is the status text. Trellis keeps only the latest text.

- **The text is one line,** with tags that the bar draws, from this set:
  - `<colour #rrggbb>`…`</colour>` for the text's colour;
  - `<action TEXT>`…`</action>` for a region that, clicked, asks for the action TEXT, written as in section 4: `view 2`, `next_layout`.

  Trellis doesn't read the tags. A bar that doesn't know one draws what is between.
- **The installed status script** writes the workspaces that have windows, the shown one in brackets, then the layout's name: `[2] 1 5 : tall`. Each number is an action that views its workspace.

A bar is an ordinary client, usually in the toolbar (`toolbar left 400 bar`). It reaches the status through its own surface. Every surface trellis gives out serves a new interface, which extends `Surface`:

```ada
interface Screens.Status_Surface : Screens.Surface is
   procedure Watch_Status;
   --  From now on, queue a Status event (kind 7: Kind, 0, 0, 0) on this
   --  surface whenever the status text changes, and one now.

   procedure Get_Status
     (Text : out String;
      Last : out Natural);
   --  The latest status text, or none if there is no status script.

   procedure Request (Action : String);
   --  Ask for an action, written as in a status text's action tag.
   --  Fails if Action isn't one. Done as if the key script had asked,
   --  so not while the display is locked.
end Screens.Status_Surface;
```

- **The bar learns of a change from its own events,** after its surface's signal (`Notify`), and then calls `Get_Status`. Trellis still never calls a client. A bar that is slow to read misses texts in between, never the latest.
- **Only a surface that called `Watch_Status` gets Status events,** so clients that predate kind 7 never see one.
- **The bar draws the text and its own widgets.** What it shows besides the status, and how, is the bar's, as xmobar's clock is xmobar's. `dial` stays a separate surface.
- **A click on an action region is a `Request`.** Clicks reach trellis's actions through the same parser as the status text's tags. No key press is faked.

### 6. Errors

A script never stops trellis, and there is always a way to reload.

- **Trellis compiles every script when it starts,** and again on `Reload`. With the console always on the display (#1470), trellis starts once, so `Reload` is also when any change to its settings takes effect (ADR 0051, section 2).
- **A script that doesn't compile keeps its last compiled code,** if there is any. Otherwise trellis uses its built-in one: the layouts `tall` and `full`, and a key script with the bindings of section 4. The built-ins are Ada in trellis.
- **A layout that fails in a run** (an error, an exceeded budget, or a place that fails a check) is replaced, for that run, by the built-in `full`.
- **A key script that fails** applies no action, and the key goes to no window.
- **Every error is reported twice:** as a line on trellis's standard output, and as the status text, until the next run of the status script that succeeds after a `Reload`. A user without a bar sees the error the next time they add one.

### 7. Where scripts live, and the settings

Scripts are leaves of the `Settings` tree that trellis already takes (ADR 0051, section 2), so a user's own script replaces the library's in the same way a user's setting does.

| Path | Value | When missing |
|---|---|---|
| `scripts/keys` | the key script | the built-in key script |
| `scripts/status` | the status script | no status text |
| `scripts/layouts/NAME` | the layout NAME | no such layout, except the built-in `tall` and `full` |
| `layouts` | the layouts' names, in `Next_Layout`'s order | `tall full` |
| `scripts/budget` | instructions a run may take | 1,000,000 |

- **The installed scripts go in `//library/display/settings`** (ADR 0051, section 4): `keys`, `status`, and the layouts `tall`, `wide`, `full` and `grid`, with `layouts` set to `tall wide full grid`.
- **A new workspace starts with the first layout** in `layouts`, and no parameters.
- **A script can `with` another leaf of `scripts`** as a package, through HAC's file catalogue, so layouts can share helpers.

### 8. Checkpoints and takeover

- **A checkpoint saves the compiled scripts** with trellis's other memory, and a restore brings them back. Nothing is compiled after a restore.
- **The handover stream gains the workspaces:** each one's list of windows, focus, layout and parameters, and which is shown, with a new format number. Compiled scripts are not handed over: the new trellis compiles them from its settings.
- **A trellis that takes over from an older format** puts every window on workspace 1, in the order of the old windows, with the first layout.

## Consequences

- **Layouts, bindings and the bar's text change without a new trellis.** A user edits a script and presses Ctrl+Alt+Q.
- **The split tree's flexibility goes.** A layout places windows by a rule, and can't be shaped by hand as the tree could. A layout that keeps a shape in its parameters can come close.
- **Trellis grows by HAC's compiler and virtual machine,** and by a compiled copy of each script.
- **A layout costs a run of a script per change,** far more than the tree's arithmetic, but changes happen at the speed of a person.
- **Nine workspaces share trellis's 8 surfaces** until #1440, which makes workspaces of little use before it.
- **The bar can show no window's title,** because surfaces have none (Open questions).
- **The tile chords from #585 change** to the bindings in section 4, and the book's display chapter with them.

## Alternatives considered

- **Layouts in Ada, as now.** Each change needs a build and a takeover, and a user can't make one.
- **HAC in a separate process.** A runaway script couldn't freeze the display, but every layout would be a round trip, the script's state reads would be calls, and the process would need a cap on trellis that trellis must also serve. The instruction budget gives most of the safety, in one process.
- **A script that stays running,** with trellis calling its handlers by name. That needs HAC to call a script's subprogram from the host, which it can't. Running main per event needs no change to HAC, and keeps all state in the core.
- **Trellis draws the bar** from a script, as dwm and awesome do. Trellis would need text drawing and a timer, and the bar's widgets would be trellis's. A separate bar keeps drawing in clients, where ADR 0022 put it.
- **Scheme,** which already runs on Rose (#1036). Rose's programs and their interfaces are Ada, and HAC is Ada, so a script reads like the rest of the system, and checks its types before it runs.
- **Scripted toolbar packing.** ADR 0058's packing has nothing to choose between, so it stays Ada.

## Open questions

- **Window titles.** A `Set_Title` on a descendant of `Surface` would let the status script show the focused window's title.
- **Starting other programs from a key.** `New_Terminal` is the console's existing request. Starting a named command needs the console, or petal, to run it in the user's session, as the start script does (ADR 0051, section 6).
- **How the bar gets its role.** Petal's `Surface_Service` would give it a surface with `Status_Surface`, but the role names `Surface`. Whether the bar's command names the descendant interface, and petal checks it, is for the implementation.
- **Floating windows,** which xmonad has for dialogs. Windows never overlap now (ADR 0022, section 5).
- **More than one screen.** xmonad shows one workspace on each. Trellis has one root.
- **HAC's stack** (#1429) limits how deep a script can call.

## Implementation

1. HAC as a library, without the `hac` command's main program, that trellis can link.
2. The core in `Trellis_Workspaces`: workspaces, their lists, the actions, and the checks on a layout's places, with host tests in `make test-surfaces`. The built-in `tall`, `full` and key script, the handover format, the book's display chapter and the tests, for them. The tree goes.
3. Scripts in trellis: compiling from the settings, the imported names, the budget, the errors, and the installed scripts with their host tests.
4. `Screens.Status_Surface` and the Status event, in trellis.
5. A `bar` command: the status text, its tags, and clicks.
6. The handover format, the book's display chapter, and test-screen, for scripts and the bar: a layout change, and a bar showing a workspace.
