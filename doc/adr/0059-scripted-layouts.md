# 59. Trellis's layouts, keys and status are Scheme scripts

- **Status:** Accepted
- **Date:** 2026-12-08
- **Amended by:** #1715, where Shift and Q sign out (`SignOut`, code 17), Q without Shift reloads, and D asks the console for text mode (`TextMode`, code 18) (section 4); #1508, where the scripts are Scheme, run by Raven, in place of HAC (every section); and PR #1516, where a takeover makes a new machine in place of handing the old one over, and trellis needs no clock role (sections 8, 9 and 10); and [ADR 0065](0065-trellis-scripts-in-haskell.md), where the scripts are Haskell, run by Leander, which supersedes section 10, amends sections 2 to 9, and drops section 5's status text and bar; and [ADR 0058](0058-the-toolbar.md), as revised by #1462, where the toolbar's surfaces are on no workspace, and the actions act on the workspace except `close`, which acts on whichever surface has the keys (sections 1, 3 and 4); and [ADR 0068](0068-a-users-own-display.md), where Shift+Ctrl+Alt+Q, Ctrl+Alt+Q and Ctrl+Alt+D are trellis's own, handled before the key bindings are called, which never see them, and the installed `scripts/keys` no longer binds them (section 4)
- **Related:** #1472 (this decision), project 54 (Display server), #1037 (the `scheme` command, which brings Raven to Rose), blancolioni/raven#208 (Raven without `Ada.Directories`), blancolioni/raven#209 (a limit on a call), blancolioni/raven#210 (saving a VM, not planned), blancolioni/raven#212 (the clock only when timing), #1480 and #1429 (HAC's memory), #1473 (HAC as a library), #1474 (the core), #1505 (Leander for trellis), [ADR 0022](0022-display-server.md) (the display server, and its #585 and #705 amendments), [ADR 0051](0051-display-configuration.md) (display configuration), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0018](0018-credentials-after-restore.md) (the lock after a restore), [ADR 0006](0006-signals.md) (signals), #1440 (dynamic process tables), #586 (Ctrl+Alt+Return), #1470 (always on the display)
- **Amends:** [ADR 0022](0022-display-server.md), section 5 (the layout), and [ADR 0058](0058-the-toolbar.md), section 3 (input)

Amended by #1508. This ADR first made the scripts HAC programs. HAC isn't suitable in its current form. Measured on Rose, it keeps about 5.4 MB of compiler tables for each compiled program (#1480), and allocates a 2.4 MB stack for each run (#1429). Trellis would hold a compiled program for each script and run one on every event.

Leander, a Haskell compiler, is the preferred engine: xmonad is configured in Haskell. It won't be ready for a while (#1505). Until it is, the scripts are Scheme, run by Raven, which runs every script in one machine of half a megabyte and lets trellis call a script's procedures directly. Nothing outside the machine depends on Scheme, so trellis can switch to Leander later (section 10).

The core (#1474) is unchanged by this amendment, and HAC stays a library (#1473) for the `hac` command. HAC and Leander are under Alternatives considered.

Amended by PR #1516. Trellis first handed its machine over at a takeover, written to a stream by Raven (blancolioni/raven#210). It now makes a new machine and loads the scripts again, and a script keeps what must survive through trellis (section 8). Handing the machine over is under Alternatives considered. Raven now reads the clock only when its host asks it to time collections (blancolioni/raven#212), so trellis needs no clock role (section 9).

## Context

Trellis's layout is fixed in its code. The windows are the leaves of a tree of splits (ADR 0022, section 5, as amended by #585), the chords that move them are a `case` in `Take_Chord`, and the only way to change either is to build a new trellis and take over from the running one. The toolbar (ADR 0058) gives small programs a strip of the screen, but nothing tells them what the display is doing: which windows there are, or how they are laid out.

xmonad, a tiling window manager for X, splits the same work differently:

- **A small core keeps the state.** Its workspaces each hold an ordered list of windows, one of them focused, and a layout. The core does nothing on its own initiative.
- **Everything else is the user's configuration,** a program. A layout is a function from a rectangle and a list of windows to a rectangle for each window. Layout modifiers, such as `Mirror`, are functions from layouts to layouts. Key bindings are a table of actions on the state. A `logHook` runs after every change and formats the state as text.
- **The bar is a separate program,** such as xmobar. The window manager reserves its space and sends it the formatted text. The bar draws it, adds its own widgets (a clock, a battery), and turns clicks into actions.

Raven (blancolioni/raven) is an R7RS-small Scheme, written in Ada, built to be embedded. #1037 brings it to Rose as the `scheme` command.

- **A host makes a machine with `New_VM`,** with a heap of a given number of cells, 65,536 by default. Its collector copies, so a program has half of them: 32,768 cells, 256 KB of a 512 KB heap. The standard library, about 2,500 lines of Scheme, is loaded into it first.
- **The host and the machine exchange values through 16 numbered slots.** A slot holds any Scheme value: numbers, strings, symbols, lists and vectors among them. `Slot_Cons`, `Slot_Car` and the rest build and take apart lists from Ada.
- **The host gives the program procedures written in Ada,** with `Bind_Foreign_Function`. Such a procedure finds its arguments in slots 1 to N, and leaves its result in slot 1.
- **The host calls the program's procedures.** `Slot_Apply` applies the procedure in one slot to the arguments in the slots after it, and the answer replaces the procedure. A host can hold a procedure by name with `Bind_Name`.
- **What goes wrong is raised as an Ada exception** out of `Evaluate` or `Slot_Apply`, and the machine is put back first. Inside the program, R7RS's `guard` and `with-exception-handler` catch errors.
- **The machine's values live in its heap,** which is ordinary memory. A host's checkpoint keeps them.

Raven doesn't do everything this needs yet:

- **It can't be stopped.** Nothing limits how long a call runs.
- **A machine can't be written out** and read back by another process.
- **It finds its standard library through `Ada.Directories`** (blancolioni/raven#208, which #1037 waits for), and times its collections with `Ada.Calendar`.

Other facts this decision rests on:

- **Trellis has at most 8 surfaces** (`Trellis_Layout.Max_Windows`), until the process tables grow (#1440).
- **The core is done** (#1474): `Trellis_Workspaces` holds the workspaces and their actions, with the built-in layouts `tall` and `full` and the key bindings of section 4 in Ada, and handover format 6 carries them.
- **Surfaces have no titles.** A surface is pixels and input (ADR 0022, section 7), with nothing that names it.
- **Ctrl+Alt+Return asks the console for a new terminal** (#586): trellis invokes the signal cap the console gave with `Notify_Requests`.
- **Trellis never calls a client.** Calls go down, from a client to trellis to the root, and signals come up (#583), so a client that is calling trellis can't deadlock with it.
- **Interfaces can only be extended or retired** since 0.4.1.

## Decision

### 1. A core in Ada, policy in Scheme

Trellis keeps what it does now, in Ada: surfaces, damage, the background, the pointer and cursor, the keyboard, focus, the lock, the toolbar strip and its packing (ADR 0058, sections 1 and 2), checkpoints and takeover. Its layout follows xmonad's model, in `Trellis_Workspaces` (#1474):

- **The display has 9 workspaces,** numbered 1 to 9, and shows one at a time.
- **Each workspace holds an ordered list of its windows,** one of them focused if there are any. The first is the *master*. Each workspace also has a layout, named, and a set of parameters: named integers, such as `ratio`.
- **A new surface goes on the shown workspace,** in front of the focused window, and takes the focus. The toolbar's surfaces are not on any workspace.
- **A window on a hidden workspace keeps its surface.** It isn't drawn, it gets no pointer events, and it loses the focus if it had it. Its client may go on drawing. When its workspace is shown again, trellis copies its whole surface to the root.
- **While the display is locked,** the lock surface's workspace is shown, and the unlock shows the one that was shown before (ADR 0018).
- **The split tree is gone** (#1474), with its chords (Ctrl+Alt+H and V) and divider dragging.

Scheme procedures decide the rest:

- **A layout** places the shown workspace's windows (section 3).
- **`on-key`** turns a chord into actions (section 4).
- **`status-text`** formats the state as text for a bar (section 5).

### 2. One machine, called for each event

- **Trellis makes one Raven machine** when it starts, and gives it trellis's procedures (the tables below and in sections 4 and 5). It then evaluates the scripts in its settings (section 7). The scripts define procedures, and register their layouts.
- **Trellis calls a procedure for each event,** with `Slot_Apply`, and reads its answer from slot 1.
- **The program's own definitions last.** A script can keep values between calls, and a checkpoint keeps them with trellis's other memory. What the display must not lose is still the core's: the workspaces, their windows, layouts and parameters. A script's own values are a cache, which `Reload` starts again (section 6).
- **A call's actions take effect when it returns,** all together, and only if it returns without an error. A call that fails part-way changes nothing.
- **Each call has a budget of instructions,** 1,000,000 by default, which the setting `scripts/budget` changes (section 7). Raven gains a limit that its host sets, and raises an exception at it (blancolioni/raven#209). Counting instructions, not time, means the limit is the same on the host and in a test.
- **What a script writes,** with `display` or `write`, goes to trellis's standard output, for debugging.
- **Trellis gives the program no foreign values.** Everything it passes is a number, a symbol, a string or a list of them, so the machine holds nothing that only this trellis could name. Section 8 relies on it.

Every procedure the scripts are given can read the state:

| Procedure | What it gives |
|---|---|
| `(workspace)` | the shown workspace, 1 to 9 |
| `(window-count)` | how many windows the shown workspace has |
| `(window-count-of w)` | how many windows workspace `w` has |
| `(focused-window)` | the position of the focused window, counting from 1 at the master, or 0 |
| `(layout-name)` | the shown workspace's layout, a symbol |
| `(parameter name default)` | the shown workspace's parameter `name`, a symbol, or `default` if it has none |

### 3. Layouts

A script registers a layout with `(define-layout name procedure)`. Trellis calls the shown workspace's layout whenever anything it could depend on changes: a window comes or goes, the focus moves, the order changes, a parameter changes, the workspace or its layout changes, or the area changes (the toolbar strip appears or goes).

- **A layout is called with the area and the number of windows:** `(layout x y width height count)`. The area is the root without the toolbar strip and its gutter.
- **It returns a list of places,** each `(index x y width height)` in the root's pixels, where `index` is a window's position in the list, counting from 1 at the master.
- **Gutters are the layout's.** Trellis adds none, and the background shows wherever no window is. The installed layouts leave 4 pixels, as now.
- **A window it doesn't place isn't shown,** as on a hidden workspace. A `full` layout places only the focused window.
- **A layout's places are checked.** Each must be inside the area, at least 32 pixels each way, and no two may overlap. A window placed twice, or a place that fails a check, is an error (section 6). Windows still never overlap, so the root's buffer is still the composed screen (ADR 0022, section 5).
- **A client gets a Size event only when its size changes.** A window that only moves is redrawn where it now is.

`tall`, with the master on the left:

```scheme
(define-layout 'tall
  (lambda (x y width height count)
    (let* ((gutter 4)
           (master (quotient (* (- width gutter) (parameter 'ratio 50)) 100))
           (each (if (> count 1)
                     (quotient (- height (* (- count 2) gutter)) (- count 1))
                     height)))
      (cond ((= count 0) '())
            ((= count 1) (list (list 1 x y width height)))
            (else
             (cons (list 1 x y master height)
                   (let loop ((i 2))
                     (if (> i count)
                         '()
                         (cons (list i
                                     (+ x master gutter)
                                     (+ y (* (- i 2) (+ each gutter)))
                                     (- width master gutter)
                                     each)
                               (loop (+ i 1)))))))))))
```

A layout is a procedure, so a procedure can make one from another, as xmonad's modifiers do. `mirror` turns a layout on its side, so that `(define-layout 'wide (mirror (layout 'tall)))` puts the master along the top:

```scheme
(define (mirror layout)
  (lambda (x y width height count)
    (map (lambda (place)
           (list (car place)
                 (caddr place) (cadr place)
                 (car (cddddr place)) (cadddr place)))
         (layout y x height width count))))
```

`(layout name)` gives a registered layout. The installed scripts include `mirror` in `scripts/library/layouts` (section 7).

### 4. Keys

Amended by [ADR 0068](0068-a-users-own-display.md). Shift+Ctrl+Alt+Q signs out, Ctrl+Alt+Q reloads and Ctrl+Alt+D moves to text mode in trellis itself, before it calls the key bindings, whatever scripts are loaded, so that a user's own bindings can't take away the way off the display. The bindings never see these three chords, and the installed `scripts/keys` no longer binds them. `sign-out`, `text-mode` and `reload` stay actions, which a script can bind to other keys.

The reserved chord stays Control and Alt (ADR 0022, section 5). Trellis calls `(on-key key modifiers)` for each key pressed with both, with its code and modifiers as `Rose.Keys` gives them. It answers by calling actions:

| Action | What it does |
|---|---|
| `(focus-next)`, `(focus-previous)`, `(focus-master)` | move the focus in the shown workspace's order |
| `(swap-next)`, `(swap-previous)`, `(swap-master)` | move the focused window in that order |
| `(view w)` | show workspace `w` |
| `(shift-to w)` | move the focused window to workspace `w` |
| `(next-layout)`, `(set-layout name)` | change the shown workspace's layout |
| `(set-parameter name value)`, `(adjust name by)` | change one of its parameters |
| `(close)` | ask the focused window's client to close it (a Close event, as now) |
| `(new-terminal)` | ask the console for a terminal, as Ctrl+Alt+Return does now |
| `(reload)` | read the settings again, the background's among them, and load every script (section 6) |
| `(pass)` | give the key to the focused window, as if it were no chord |
| `(sign-out)` | ask the console to end the session signed in at it (amended by #1715) |
| `(text-mode)` | ask the console to move back onto the screen, as Ctrl+Alt+D (amended by #1715) |

- **A chord that `on-key` does nothing with goes to the focused window.** `(pass)` says so explicitly.
- **No chord is reserved for anything but `on-key`.** Ctrl+Alt+D, which the console takes now, is retired with the console always on the display (#1470), and is an ordinary key here.
- **The pointer stays the core's.** A button going down over a window gives it the focus, and over a toolbar surface, as ADR 0058, section 3 says. There is no divider to drag.
- **While the display is locked, `on-key` isn't called,** and no action applies (ADR 0018, section 5).

The installed `scripts/keys` binds:

| Ctrl+Alt with | Action |
|---|---|
| Down, Up | `(focus-next)`, `(focus-previous)` |
| Shift and Down, Up | `(swap-next)`, `(swap-previous)` |
| Return | `(new-terminal)` |
| Shift and Return | `(swap-master)` |
| Space | `(next-layout)` |
| `[`, `]` | `(adjust 'ratio -5)`, `(adjust 'ratio 5)` |
| 1 to 9 | `(view w)` |
| Shift and 1 to 9 | `(shift-to w)` |
| W | `(close)` |
| Q | `(reload)` |
| Shift and Q | `(sign-out)` (amended by #1715; before it, Q reloaded with or without Shift) |
| D | `(text-mode)` (amended by #1715) |

### 5. Status, and the bar

`status-text` is xmonad's `logHook`. Trellis calls `(status-text)` after anything that changes what `workspace`, `window-count-of`, `focused-window` or `layout-name` give, and the string it returns is the status text. Trellis keeps only the latest text.

- **The text is one line,** with tags that the bar draws, from this set:
  - `<colour #rrggbb>`…`</colour>` for the text's colour;
  - `<action TEXT>`…`</action>` for a region that, clicked, asks for the action TEXT: an action of section 4, written as its name and arguments without the parentheses, such as `view 2` or `next-layout`.

  Trellis doesn't read the tags. A bar that doesn't know one draws what is between.
- **The installed `scripts/status`** writes the workspaces that have windows, the shown one in brackets, then the layout's name: `[2] 1 5 : tall`. Each number is an action that views its workspace.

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
   --  Fails if Action isn't one. Done as if on-key had asked, so not
   --  while the display is locked.
end Screens.Status_Surface;
```

- **The bar learns of a change from its own events,** after its surface's signal (`Notify`), and then calls `Get_Status`. Trellis still never calls a client. A bar that is slow to read misses texts in between, never the latest.
- **Only a surface that called `Watch_Status` gets Status events,** so clients that predate kind 7 never see one.
- **The bar draws the text and its own widgets.** What it shows besides the status, and how, is the bar's, as xmobar's clock is xmobar's. `dial` stays a separate surface.
- **A click on an action region is a `Request`.** Trellis reads the action with a parser of its own that knows only section 4's actions. It never evaluates a client's text as Scheme: any client with a surface could then run code in trellis's machine.

### 6. Errors

Nothing a script does stops trellis, and there is always a way to reload.

- **Trellis loads the scripts when it starts,** and again on `(reload)`. It loads them into a new machine, and keeps the old one until the new one has loaded. With the console always on the display (#1470), trellis starts once, so `(reload)` is also when any change to its settings takes effect (ADR 0051, section 2).
- **Loading fails** if a form raises, or if Raven gives up on one (`Forms_Abandoned` goes up). Trellis then keeps the old machine, if there is one. Otherwise it uses its built-ins, in Ada (#1474): the layouts `tall` and `full`, and the key bindings of section 4.
- **A loaded layout is tried before it is used:** trellis calls it for 1, 2 and 3 windows on the whole root, and checks the places. A layout that fails is left out, and reported. Scheme checks no types before a procedure runs, so this finds what a compiler would have found in the common cases.
- **A layout that fails in a call** (an error, an exceeded budget, or a place that fails a check) is replaced, for that call, by the built-in `full`.
- **`on-key` that fails** applies no action, and the key goes to no window.
- **Every error is reported twice:** as a line on trellis's standard output, and as the status text, until the next call of `status-text` that succeeds after a reload. A user without a bar sees the error the next time they add one.

### 7. Where scripts live, and the settings

Scripts are leaves of the `Settings` tree that trellis already takes (ADR 0051, section 2), so a user's own script replaces the library's in the same way a user's setting does. Trellis evaluates them in this order:

| Path | What it holds | When missing |
|---|---|---|
| `scripts/library/NAME` | procedures the other scripts use, in order of NAME | nothing |
| `scripts/layouts/NAME` | the layout NAME, registered with `define-layout` | no such layout, except the built-in `tall` and `full` |
| `scripts/keys` | `on-key` | the built-in key bindings |
| `scripts/status` | `status-text` | no status text |

and reads these settings:

| Path | Value | When missing |
|---|---|---|
| `layouts` | the layouts' names, in `next-layout`'s order | `tall full` |
| `scripts/budget` | instructions a call may take | 1,000,000 |
| `scripts/heap` | cells in the machine's heap | Raven's default, 65,536 |

- **The installed scripts go in `//library/display/settings`** (ADR 0051, section 4): `library/layouts` (with `mirror`), `keys`, `status`, and the layouts `tall`, `wide`, `full` and `grid`, with `layouts` set to `tall wide full grid`.
- **A new workspace starts with the first layout** in `layouts`, and no parameters.
- **Trellis evaluates each leaf's text itself.** Scripts don't `import` each other from files, so Raven needs no file system to load them.

### 8. Checkpoints and takeover

- **A checkpoint saves the machine** with trellis's other memory, and a restore brings it back, with every definition and every value a script kept. Nothing is loaded after a restore.
- **The handover stream carries the workspaces** in format 6 (#1474): each one's list of windows, focus, layout and parameters, which is shown, and the one to show at the unlock.
- **The machine isn't handed over.** The new trellis makes a new machine and loads the scripts from its settings, as at a start. So a takeover runs the new build's Raven, its Scheme library, and the scripts as they are now.
- **What a script wants kept goes through trellis.** `(trellis-set! name value)` keeps a value under a symbol, and `(trellis-get name default)` reads it back, or `default` if there is none. The old trellis writes these values after the workspaces, in format 7, and the new one reads them before it loads the scripts. A value is a number, string, symbol or boolean, or a list of them, and `trellis-set!` of anything else is an error (section 6). Everything else a script defined starts again, from its text.
- **Raven doesn't implement `Replaceable`.** That interface is Rose's, and Raven is a library for any Ada program. Trellis implements `Replaceable`, as it does now. The `scheme` command (#1037) replays its session in a new machine.
- **A trellis that takes over from an older format** puts every window on workspace 1, in the order of the old windows, with the first layout.

### 9. What trellis is given

- **No role for Raven.** Raven reads `Ada.Calendar.Clock` only to time its collections, and only after its host turns timing on (blancolioni/raven#212). Trellis leaves timing off, so it needs no `Clock_Service` role, which would need an opened clock on Rose (#1455).

### 10. A later engine

Raven is the engine until Leander is ready (#1505). Switching then replaces the machine, and only the machine:

- **The core stays in Ada:** the workspaces, their windows, layouts and parameters, the lock, and the built-ins (#1474). No engine holds anything the display must not lose.
- **The boundary is the engine's procedures and actions,** named in sections 2 to 5, and the values they exchange: numbers, symbols, strings and lists. Leander gives a script the same procedures and actions, and trellis's Ada around them stays.
- **Scripts are leaves of `scripts`** (section 7), named by their role, not by their language. A switch installs new scripts in `//library/display/settings`, and a user's own Scheme scripts stop loading, which is reported as any failed load is (section 6).
- **`Status_Surface` and the action parser don't change** (section 5), so bars don't notice a switch.
- **No machine is handed over** (section 8), so a switch needs no conversion. The values kept through trellis are numbers, strings, symbols, booleans and lists, which a Leander script can read too.

## Consequences

- **Layouts, bindings and the bar's text change without a new trellis.** A user edits a script and presses Ctrl+Alt+Q.
- **Layouts compose.** A layout made from another, as `wide` is from `tall`, is a line of Scheme.
- **The scripts are Scheme,** and don't read like the rest of Rose. Mistakes that Ada would refuse to compile show up when a procedure runs. Trying each layout at load (section 6) finds the common ones.
- **The split tree's flexibility goes.** A layout places windows by a rule, and can't be shaped by hand as the tree could. A layout that keeps a shape in its parameters can come close.
- **Trellis grows by Raven,** about 21,000 lines of Ada, its standard library, and a heap of half a megabyte by default.
- **A layout costs a call per change,** and sometimes a collection, far more than the tree's arithmetic, but changes happen at the speed of a person.
- **Nine workspaces share trellis's 8 surfaces** until #1440, which makes workspaces of little use before it.
- **The bar can show no window's title,** because surfaces have none (Open questions).
- **The tile chords from #585 changed** to the bindings in section 4 with #1474, and the book's display chapter with them.
- **A switch to Leander replaces the scripts,** a user's own among them (section 10). The core, the bars and the settings' layout stay.
- **Raven gains a limit on a call,** which the `scheme` command also wants, for a REPL that loops.
- **A script's own definitions start again at a takeover.** Only what it keeps with `trellis-set!` survives one. A checkpoint and a restore keep everything (section 8).

## Alternatives considered

- **Layouts in Ada, as now.** Each change needs a build and a takeover, and a user can't make one.
- **HAC, which this ADR first chose,** isn't suitable in its current form. Scripts would be Ada, checked before they run, and would read like the rest of the system. But HAC runs a whole main program for each event, can't call a script's procedures, and passes only scalars and strings. Measured on Rose, it keeps about 5.4 MB of compiler tables for each compiled program (#1480) and allocates a 2.4 MB stack for each run (#1429): about 32 MB for the installed scripts, and twice that during a reload. Fixing both needs two changes to HAC, each touching hundreds of places. Raven needs neither.
- **Leander now,** the preferred engine: a Haskell 2010 compiler with Skit, its combinator machine (#1481, built for Rose by #1482). Scripts would be in xmonad's own language, with types checked before they run. It isn't ready, so it is the engine to switch to later (section 10), not the first. But xmonad's configuration uses multi-parameter classes, existential types and `Typeable`, which Haskell 2010 lacks, so layouts would be records of closures and messages a closed type (#1505). Leander needs more of the language (list comprehensions, sections, `where` on alternatives, Haskell's layout rule, standard modules), Skit needs a limit on an evaluation (blancolioni/skit#47), and the host needs every failure returned to it (blancolioni/leander#194). Skit takes its terms in blocks of 16 MiB (#1485), where Raven's whole heap is half a megabyte.
- **Handing the machine over at a takeover,** which this ADR first chose: Raven would write a machine to an Ada stream and read it back in another process (blancolioni/raven#210). Every value a script kept would survive without its help. But the stream would carry the old build's Scheme library and scripts into the new trellis, which is usually what a takeover is meant to replace. It would also need a format tied to Raven's heap and tables, renumbered at each change to them. The values a script keeps through trellis cover what the scripts need.
- **Scripts in a separate process.** A runaway script couldn't freeze the display, but every layout would be a round trip, and the process would need a cap on trellis that trellis must also serve. The instruction budget gives most of the safety, in one process.
- **Trellis draws the bar** from a script, as dwm and awesome do. Trellis would need text drawing and a timer, and the bar's widgets would be trellis's. A separate bar keeps drawing in clients, where ADR 0022 put it.
- **Evaluating a bar's requests as Scheme.** A click could send any expression. Any client with a surface could then run code in trellis's machine, so a request is one of section 4's actions, read by a fixed parser.
- **Scripted toolbar packing.** ADR 0058's packing has nothing to choose between, so it stays Ada.

## Open questions

- **Window titles.** A `Set_Title` on a descendant of `Surface` would let `status-text` show the focused window's title.
- **Starting other programs from a key.** `(new-terminal)` is the console's existing request. Starting a named command needs the console, or petal, to run it in the user's session, as the start script does (ADR 0051, section 6).
- **How the bar gets its role.** Petal's `Surface_Service` would give it a surface with `Status_Surface`, but the role names `Surface`. Whether the bar's command names the descendant interface, and petal checks it, is for the implementation.
- **A REPL on trellis's machine.** A user could change layouts while they run, as Emacs users change Emacs. It needs a cap on trellis to evaluate with, which only the signed-in user should hold.
- **Floating windows,** which xmonad has for dialogs. Windows never overlap now (ADR 0022, section 5).
- **More than one screen.** xmonad shows one workspace on each. Trellis has one root.

## Implementation

1. Raven for the userland run-time system: a library project, as `projects/hac_library.gpr` is for HAC (#1473), which trellis and the `scheme` command (#1037) both use. It waits for blancolioni/raven#208.
2. In Raven: a limit on a call (blancolioni/raven#209).
3. Done (#1474): the core in `Trellis_Workspaces`, with the built-in `tall`, `full` and key bindings, handover format 6, the lock's workspace, host tests, the book's display chapter, and the self test and test-screen for them. The tree went.
4. Scripts in trellis: the machine, the procedures of sections 2 to 4, loading from the settings, the budget, the errors and the trial of layouts, and the installed scripts with their host tests. (#1475)
5. `Screens.Status_Surface`, the Status event and the action parser, in trellis, with `status-text`. (#1476)
6. A `bar` command: the status text, its tags, and clicks. (#1477)
7. Handover format 7, with the values scripts keep through `trellis-set!`, and a new machine at a takeover; the book's display chapter; and test-screen: a layout change, and a bar showing a workspace. (#1478)
