# 68. A user's own display

- **Status:** Accepted. Implemented in #1326 (PR #1747), #1733 (PR #1737) and #1734 (PR #1752), and in the book (#1735).
- **Date:** 2026-12-18
- **Related:** #1716 (this decision), #1326 (a user's own background, which this decision takes in), project 54 (Display server), [ADR 0022](0022-display-server.md) (the display server), [ADR 0042](0042-configuration-as-a-tree.md) (configuration, section 7: installed defaults and overrides), [ADR 0051](0051-display-configuration.md) (display configuration), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0059](0059-scripted-layouts.md) (scripted layouts), [ADR 0065](0065-trellis-scripts-in-haskell.md) (trellis scripts in Haskell), [ADR 0067](0067-signing-in-on-the-display.md) (signing in on the display), #1715 (no terminal at sign-in)
- **Amends:** [ADR 0051](0051-display-configuration.md), section 5 (overrides of every leaf, not only the background, and its open question) and section 7 (what isn't configured); [ADR 0059](0059-scripted-layouts.md), section 4 (three chords that no script binds)
- **Amended by:** #1326, where the console finds the overrides itself, since it holds the signed-in user's `User` cap for the start script, so there is no `Session_Console.Set_Display_Settings` and the supervisor doesn't change; and `Set_Overrides` is an operation of `Screens.Display`, the cap the console already holds, not a new interface (section 3)

## Context

Trellis is configured for everyone. Its `Settings` tree, `//library/display/settings` (ADR 0051, section 4), holds:

- the background (ADR 0051, section 2);
- the layouts and the key bindings, as Leander scripts (ADR 0059, section 7, and ADR 0065, section 5);
- the toolbar's edge and height (ADR 0058, section 5);
- the sign-in surface's size (ADR 0067).

What a user has of their own is the display start script, `home/package-state/display/start` (ADR 0051, section 6), which the console runs when the user's session reaches the display. Since #1715, signing in opens nothing else, so the start script is the only thing that decides what a user sees.

ADR 0051, section 5, already decided how a user overrides the background: the overrides are in the user's package state, the supervisor hands them to the console at sign-in, and the console gives them to trellis. That is #1326, still open. Nothing in it is particular to the background. The same path can carry every leaf of trellis's settings.

Three things are new once a user's scripts are among those leaves:

- **The way off the display is in a script.** Sign-out (Shift+Ctrl+Alt+Q), text mode (Ctrl+Alt+D) and reload (Ctrl+Alt+Q) are actions that `scripts/keys` returns (ADR 0065, section 4). A user's own `keys` that leaves them out would leave the user no way to sign out, or back to text, from the keyboard.
- **The scripts run in trellis,** which holds every surface. A Leander script is a pure function: it reads no files and gets only what trellis passes in, the shown workspace's state (ADR 0065, sections 2 and 5). Only the signed-in user's windows are on the display. What a script can cost is the step budget and the heap, which trellis's settings set.
- **Loading scripts takes seconds.** A load of the installed scripts took 4 to 5 seconds under QEMU (#1505). A module whose text hasn't changed isn't compiled again (ADR 0065, section 8).

## Decision

### 1. A user overrides trellis's settings, leaf by leaf

- **The overrides are in `home/package-state/display/settings/`,** in the same shape as `//library/display/settings`, as ADR 0051, section 5, has it for the background. A user's file at `.../settings/toolbar/edge` overrides that leaf, and every other leaf still comes from the installed settings.
- **Trellis looks each leaf up in the overrides first, then in its `Settings`.** This is `Rose.Configuration`'s lookup through layers (ADR 0042, section 7, #732): the overrides are a layer in front of the installed settings, and nothing merges trees.
- **Every leaf can be overridden but those reserved to the installer:**

  | Path | Why it is reserved |
  |---|---|
  | `sign-in/width`, `sign-in/height` | The sign-in surface is shown when nobody is signed in, so no user's overrides apply then. |
  | `scripts/budget`, `scripts/heap` | They bound the time and memory a script takes in trellis, which every user shares. |

  Trellis reads these from its `Settings` only. An override of one is ignored, and reported as a bad leaf is (ADR 0051, section 2).
- **Scripts are leaves,** so a user's own `scripts/keys`, a layout under `scripts/layouts/`, a module under `scripts/library/`, or a different `layouts` list, overrides the installed one leaf by leaf. A user's layout that imports the installed `scripts/library/layouts` still finds it.

### 2. What opens at sign-in stays the start script

- **The start script, `home/package-state/display/start`, is what opens.** It runs in the user's session, with the user's authority (ADR 0051, section 6). A terminal, or a dial in the toolbar, is a line in it.
- **Trellis's settings name no programs.** As in ADR 0051, section 6, trellis can't give a program the user's caps, and every window opens through the session.
- **A user with no start script sees no windows.** There is no installed default start script: as #1715 decided, what opens is the user's choice. Ctrl+Alt+Return opens a terminal, and the book's display chapter shows how to write a start script.

### 3. The overrides reach trellis at sign-in, and leave at sign-out

This is ADR 0051, section 5's path, for the whole tree:

- **The console finds them when the session reaches the display:** at sign-in on the display, and at Ctrl+Alt+D. It finds `package-state/display/settings` in the user's home, through the user's `User` cap, which the supervisor gives it with the session's other caps. It looks each time, since the user may have made them since signing in, and a restored session doesn't start again. If the user has no overrides, there are none to give.

  Amended by #1326. This section first had the supervisor find them, and give them to the console with a new `Session_Console.Set_Display_Settings`. The console already holds the `User` cap for the start script (ADR 0051, section 6), so it finds them itself.
- **The console gives them to trellis,** with a new operation of `Screens.Display`, which the console holds while it is on trellis:

  ```ada
  procedure Set_Overrides (Overrides : interface Common.Tree);
  --  Overrides is a layer in front of the display's Settings, from now
  --  until the next call. A null tree removes it.
  ```

  The console keeps the tree for the session, and gives it to each trellis it starts while the session lasts, as at Ctrl+Alt+D.

  Amended by #1326. This section first named a new interface, `Screens.Display_Settings`, which trellis would have had to give the console as a second cap. `Set_Overrides` is on `Screens.Display`, as `Notify_Sign_Out` is (#1715).
- **At `End_Session` the console calls `Set_Overrides` with a null tree,** before it rescinds the session's `Window_Opener` and locks the display. The sign-in page and the next user see the installed settings.
- **`Set_Overrides` applies the new layer as a reload does** (section 4), and only what changed: a new background is composed again, a new toolbar edge or height moves the strip (ADR 0058, section 5), and the scripts are loaded again only if either layer, the old or the new, has a leaf under `scripts/` or a `layouts` leaf.
- **A workspace whose layout is gone takes the first in `layouts`.** A user's own layout leaves with their overrides, and the workspace it was on is empty by then.

### 4. A change takes effect at once, on a reload

- **A reload reads through both layers again** (ADR 0059, section 6). The overrides are a cap on the user's directory, not a copy, so a change the user has made since sign-in shows at the next reload, as a change to the installed settings would.
- **So a user changes their display and presses Ctrl+Alt+Q.** This answers ADR 0051's open question, a command to apply a change at once: reload is that command, and no new one is needed.

### 5. Three chords no script binds

- **Trellis handles three chords in Ada,** before it calls `onKey`, whatever scripts are loaded:

  | Chord | Action |
  |---|---|
  | Shift+Ctrl+Alt+Q | sign-out |
  | Ctrl+Alt+D | text mode |
  | Ctrl+Alt+Q | reload |

  They are the way off the display, and the way back from a script that has gone wrong. With them fixed, no `keys`, the user's or the installed one, can take them away.
- **The installed `scripts/keys` stops binding them,** and `onKey` never sees them. `SignOut`, `TextMode` and `Reload` stay actions (ADR 0065, section 4), so a script can still bind them to other keys as well.
- **The chords stay as #1715 chose them,** and as ADR 0022 has its fixed chords: so that the display can always be used, and left, with the keyboard alone.

### 6. A user's scripts that fail

ADR 0059, section 6, holds, with one change for the layers:

- **If the scripts don't load with the overrides,** trellis loads the installed settings' scripts alone, and reports why the user's failed, as any failed load is reported. It falls back to its built-ins only if the installed scripts fail too.
- **A user's layout that fails in a call** is replaced for that call by the built-in `full`, and a user's `onKey` that fails applies no action, as now. The three chords of section 5 work either way.

### 7. Checkpoints, restores and updates

- **A checkpoint keeps the overrides,** as it keeps the rest of trellis: the layer's cap, the loaded scripts and the composed background. A restore needs nothing new, and the display unlocks for the session's user with their settings already applied.
- **An update that replaces trellis** ([ADR 0032](0032-replacing-a-running-process.md), #830) hands over the workspaces, not the overrides' cap. The new trellis starts with the installed settings, and the user's come back at their next sign-in, or at Ctrl+Alt+D when the console gives them again.

## Implementation

1. **The overrides, with the background as their first use** (#1326, which this decision takes over): `Session_Console.Set_Display_Settings`, the supervisor's lookup, `Screens.Display_Settings.Set_Overrides`, trellis's layer in front of its `Settings`, the reset at `End_Session`, the console giving them again at Ctrl+Alt+D, and reload reading through both layers. The toolbar's leaves come with it, since trellis reads them as it reads the background. test-screen signs in as a user with an override colour and checks a background pixel before and after signing out.
2. **The reserved leaves and the three fixed chords** (sections 1 and 5): trellis reads `sign-in/*`, `scripts/budget` and `scripts/heap` from its `Settings` only, and handles the three chords in Ada; the installed `scripts/keys` drops them. Host tests in `make test-surfaces`. This step doesn't need step 1, and can go first.
3. **A user's scripts** (sections 3 and 6): loading the scripts again at `Set_Overrides` when either layer has a script or `layouts` leaf, the fallback to the installed scripts, and a workspace whose layout is gone. Host tests in `trellis_scripts_tests`; test-screen signs in as a user whose `scripts/keys` drops sign-out, and signs out with Shift+Ctrl+Alt+Q.
4. **The book:** the display chapter gains a section on a user's own display (the overrides, the start script, reload), and ADR 0051 and ADR 0059 gain their Amended-by lines.

## Consequences

- **Each user has their own display,** with their background, layouts, keys and toolbar, without changing anyone else's, and the sign-in page always shows the installed settings.
- **One mechanism for all of trellis's settings.** #1326's work isn't redone for each kind of setting, and the toolbar's user settings, which ADR 0058 left to #1326, come with it.
- **A user's scripts can cost a few seconds at sign-in and at sign-out,** while trellis loads them, and then loads the installed ones again. Leander's module cache keeps an unchanged module, so most of the second load is the cached installed modules. A user without script overrides pays nothing.
- **Three chords are no longer the scripts'.** A user can't rebind sign-out, text mode or reload, and the installed `scripts/keys` gets three lines shorter.
- **A new user sees an empty display** until they write a start script or press Ctrl+Alt+Return.
- **A user's mistakes cost only that user.** A failed load falls back to the installed scripts, and the budget and heap are the installer's.

## Alternatives considered

- **Keeping #1326 as written, for the background only,** and extending it later. The interfaces would be the same, and the second step would only widen what trellis reads from the layer. Deciding the whole tree now keeps the reserved leaves and the script fallback in one place.
- **A per-user trellis,** started by the session. Each user's scripts would run in their own process. But trellis holds the root, the sign-in surface and the lock, and the console starts it; two display servers can't share the screen.
- **A launch list in trellis's settings,** for what opens at sign-in. ADR 0051, section 6, rejected it: whoever builds trellis's tree would need launch caps for the user's programs.
- **An installed default start script** that opens a terminal. #1715 took the terminal away so that what opens is the user's choice; a default would bring it back by another path.
- **Fixing the chords only while a user's overrides apply.** The installed `keys` would keep them otherwise. But the installed script can also fail to load, and the rule is simpler with no exception.
- **Copying the overrides at sign-in,** instead of reading through a cap. A change would then need a new sign-in, and reload couldn't apply it.

## Open questions

- **A user's settings at the lock after a restore.** ADR 0067 leaves the sign-in page with the installed settings. At the lock the session's user is known, and their background could be shown behind the page.
- **Settings while the user is signed in on text only.** The overrides reach trellis whenever the console gives them, so Ctrl+Alt+D after a text sign-in applies them, but nothing yet tells the user that a leaf was refused.
- **Carrying the overrides through an update** (section 7), if waiting for the next sign-in proves a nuisance. The handover would need to carry a cap.
