# 65. Trellis's scripts are Haskell, run by Leander

- **Status:** Accepted
- **Date:** 2026-12-14
- **Amended by:** #1476 and #1477 (2026-12-14): trellis has no status text and no bar, since observability ([ADR 0054](0054-observing-the-system.md)) covers what they were for (sections 1, 2, 3, 5 and 9)
- **Related:** #1505 (Leander for trellis, and its measurements), #1481 (the Leander port), #1472 (trellis like xmonad), #1478 (handover with kept values), #1476 and #1477 (status and the bar, not planned), blancolioni/leander#280 (module sources supplied by the host), blancolioni/leander#279 (memory kept by each evaluation), blancolioni/leander#194 (failures returned to the host), blancolioni/leander#290 (loading a handle from images), Leander's ADR 0004 (foreign exports and host bindings), [ADR 0059](0059-scripted-layouts.md) (trellis's scripts), [ADR 0060](0060-package-caches.md) (package caches), [ADR 0062](0062-library-roles.md) (library roles), [ADR 0054](0054-observing-the-system.md) (observability)
- **Supersedes:** [ADR 0059](0059-scripted-layouts.md), section 10 (a later engine)
- **Amends:** [ADR 0059](0059-scripted-layouts.md), sections 2 to 9, wherever they name Raven, Scheme, a procedure the scripts are given, or an action a script calls

## Context

ADR 0059 makes trellis's layouts, key bindings and status text scripts, which trellis loads from its settings and calls for each event. The scripts are Scheme, run by Raven, until Leander is ready (section 10). Its boundary is Scheme's: a script reads the state by calling trellis's procedures (`parameter`, `focused-window`, `window-count`), and a key binding acts by calling trellis's actions (`view`, `swap-next`), which take effect when the call returns.

#1505 measured Leander for this on 2026-12-13, with trellis's scripts ported to Haskell. The language and its speed inside Haskell were ready. Calling Leander once for each event was not: each call compiled the text of an expression, taking 30 to 50 ms, and kept its memory.

Leander's ADR 0004 answers that with foreign exports:

- **A module declares what a host may call,** with `foreign export skit "name" entity :: T`, where `T` is a type a host can exchange: `Int`, `Bool`, `Char`, `String`, `()`, and lists and tuples of these, with an `IO` result allowed. The compiler checks the entity against the type.
- **A host finds an export by name and checks its type** (`Leander.Calls.Find`), then calls it with values as often as it likes (`Call`, `Try_Call`). A call compiles nothing and installs nothing, and its result is forced before it returns.
- **`leander --ada-binding` writes a typed Ada package** from a module of type synonyms, its *specification*: a private type for each synonym for a function type, with `Find_<Kind>`, `<Kind>_Names` and a `Call` that takes and returns Ada types. A script imports the same specification, so its exports are checked against the host's types when it compiles, and `Find` checks them again when trellis loads it.

Measured again on Rose under QEMU on 2026-12-13 (#1505), with the same scripts as exports:

| Per event | Leander, text compiled each time | Leander, foreign export | Raven |
|---|---|---|---|
| `tall` layout | about 47 ms | **2.3 to 2.7 ms** | 3 to 6 ms |
| key | about 27 ms | **1.0 to 1.3 ms** | about 3 ms |
| heap growth over the calls | about 70 MB per 600 calls | **none over 6,000 calls** | none |

Other facts this decision rests on:

- **A Leander handle is large.** The `leander` command's heap was about 21 MB once the Prelude was loaded, and about 22 MB with the trellis scripts, against Raven's 1.9 MB for the same scripts. Creating it took several seconds under QEMU.
- **Leander loads modules from files.** A host can't yet hand it a module's text (blancolioni/leander#280), and trellis's scripts are leaves of its settings (ADR 0059, section 7).
- **The `leander` command finds its standard library** through `//state`, the package state of `Language.Leander` over its library, and keeps the images of the modules it compiles in `//cache` (ADR 0060). The library's modules are installed with their images.
- **#1476, #1477 and #1478 are open.** Trellis has no status text yet, and its handover is still format 6, without kept values.

## Decision

### 1. Leander replaces Raven in trellis

Trellis runs its scripts with Leander, and Raven leaves trellis. The core stays in Ada, as ADR 0059 section 1 has it: the workspaces, their windows, layouts and parameters, the lock, the built-ins, and everything the display must not lose. The `scheme` command keeps Raven.

Only the engine and the scripts change. The settings' layout (section 7 of ADR 0059), the order scripts load in, the errors and their reports, and the built-ins stay as they are.

### 2. A specification, `Trellis.Host`

The boundary is a Haskell module of type synonyms, `Trellis.Host`, which Rose installs in Leander's library. Trellis's Ada side is the package that `leander --ada-binding` generates from it when Rose is built. Nobody edits that package, and a change to the boundary is a change to `Trellis.Host`.

```haskell
module Trellis.Host where

-- A workspace's parameters, by name, such as ("ratio", 50).
type Parameters = [(String, Int)]

-- A window's place: its index, counting from 1 at the master, then x,
-- y, width and height in the root's pixels.
type Place = (Int, Int, Int, Int, Int)

-- An action: its code (section 4), a name, and a number. An action that
-- takes no name or number has "" and 0.
type Action = (Int, String, Int)

-- A layout: the shown workspace's parameters, the focused window (0 for
-- none), the area's x, y, width and height, and the number of windows.
type Layout = Parameters -> Int -> Int -> Int -> Int -> Int -> Int -> [Place]

-- The key bindings: the parameters, the shown workspace, its layout's
-- name, its window count, the focused window, then the key's code and
-- modifiers as Rose.Keys gives them.
type OnKey = Parameters -> Int -> String -> Int -> Int -> Int -> Int
          -> [Action]
```

- **Trellis passes the state in, and a script gives its answer back as data.** There are no procedures to call back and no actions to call, so a script is a pure function of what trellis gives it. ADR 0059's reading procedures (section 2) become arguments, and its actions (section 4) become the values a key binding returns. They take effect when the call returns, all together, as before.
- **The specification has only what a host can exchange.** Haskell's own types for the same things are in a library module, `Trellis`, which the scripts import (section 3). Leander's generated binding refuses a list in a tuple, so a workspace's state is several arguments, not one record.

### 3. The library module `Trellis`

`Trellis`, installed beside `Trellis.Host`, is what a script is written against. It gives the scripts Haskell's own types, and functions that adapt them to the specification's:

```haskell
data Env = Env { parameter :: String -> Int -> Int
               , workspace :: Int, layoutName :: String
               , windowCount :: Int, focusedWindow :: Int }

data Action = FocusNext | FocusPrevious | FocusMaster
            | SwapNext | SwapPrevious | SwapMaster
            | View Int | ShiftTo Int | NextLayout | SetLayout String
            | SetParameter String Int | Adjust String Int
            | Close | NewTerminal | Reload | Pass | SignOut | TextMode

layout :: (Env -> Int -> Int -> Int -> Int -> Int -> [Place]) -> Host.Layout
keys   :: (Env -> Int -> Int -> [Action]) -> Host.OnKey
```

A layout is a function, so layouts compose as in xmonad and as section 3 of ADR 0059 has them: `mirror :: Layout -> Layout` is a library function, and `wide = mirror tall`.

### 4. Actions

An action's code is its place in ADR 0059's table in section 4:

| Code | Action | Name | Number |
|---|---|---|---|
| 1, 2, 3 | focus-next, focus-previous, focus-master | | |
| 4, 5, 6 | swap-next, swap-previous, swap-master | | |
| 7 | view | | the workspace |
| 8 | shift-to | | the workspace |
| 9 | next-layout | | |
| 10 | set-layout | the layout | |
| 11 | set-parameter | the parameter | its value |
| 12 | adjust | the parameter | the change |
| 13 | close | | |
| 14 | new-terminal | | |
| 15 | reload | | |
| 16 | pass | | |
| 17 | sign-out (#1715) | | |
| 18 | text-mode (#1715) | | |

Trellis turns each into a `Trellis_Workspaces.Action`, as it does a Scheme action now. An unknown code is an error (section 6 of ADR 0059), and so is an answer with more than `Trellis_Scripts.Max_Actions` actions.

### 5. Scripts are modules

Scripts stay leaves of the `scripts` setting, in ADR 0059's order (section 7). Each leaf's text is a Haskell module, which names itself:

- **A layout leaf** `scripts/layouts/NAME` exports its layout under NAME: `foreign export skit "tall" tall :: Layout`. Trellis finds each layout named in the `layouts` setting with `Find_Layout`. `define-layout` and `(layout name)` go: a layout made from another imports its module.
- **`scripts/keys`** exports `onKey :: OnKey`.
- **`scripts/library/NAME`** holds modules the others import.
- **Trellis gives Leander each leaf's text as a module's source,** and a script's imports find the leaves first, then Leander's library: the Prelude, `Trellis` and `Trellis.Host`. This is blancolioni/leander#280, which this decision needs. Scripts still don't read files.

A user's own Scheme leaves stop loading when the switch is installed. Each is reported as any failed load is (ADR 0059, section 6), and the built-ins or the installed scripts take its place.

### 6. Loading, errors and limits

ADR 0059's section 6 holds, with Leander's means:

- **Loading fails** if a leaf doesn't compile. Leander returns its diagnostics to trellis (blancolioni/leander#194), which reports them as it does a Scheme error.
- **An export of the wrong type fails at load,** when `Find` checks it against `Trellis.Host`, before anything calls it. Leander has checked every script's types before that.
- **Each layout is still tried at load,** for 1, 2 and 3 windows on the whole root, because a type doesn't check the places.
- **The budget is Leander's step limit** on a call. `scripts/budget` is in Skit's steps, and its default, 200,000, is about ten times the most any installed script takes: 19,910 steps, grid on 64 windows. A key takes 1,536 at most (#1505).
- **`scripts/heap` is the handle's size,** in Skit's cells. Its default, 131,072, is about twice the smallest that loads and runs the installed scripts, about 57,000 cells, rounded up to a power of two (#1505).
- **A call that fails** (an error, a match failure, the budget) is a failed call in the sense of section 6. `Try_Call` reports it without raising.

### 7. No values are kept through trellis

A script's functions are pure, so a script has nothing of its own to keep between calls. `trellis-set!` and `trellis-get` (ADR 0059, section 8) have no counterpart, and the handover has no kept values. A new version that takes over loads the scripts again into a handle of its own, as at a start, and the handover keeps its format, 7 since #1479, which carries the workspaces with their layouts and parameters (#1478). A script whose layout needs a value between changes keeps it in a parameter of the workspace, which the core already keeps.

A checkpoint keeps the handle with the rest of trellis's memory, as it kept Raven's machine, and nothing is loaded after a restore.

### 8. What trellis is given

- **`Language.Leander`'s library** (ADR 0062), through the library role `Language.Leander_Library`: the library's modules, `Trellis` and `Trellis.Host` among them, with their images.
- **No package state, and no `//cache`.** Trellis compiles its scripts at each start. A cache of their images was measured on Rose under QEMU (#1505). With the cache warm, a load took 3 seconds instead of 4 to 5, and the load that wrote it took 7. Most of a load is Leander loading the images it already has, which a cache in trellis can't make faster (blancolioni/leander#290). At a reload, a script whose text hasn't changed is not compiled again, since Leander's module cache keeps it.
- **No clock.** Leander reads the clock only when its host turns timing on.

The Raven library role goes.

### 9. No status text and no bar

Trellis has no status text, and there is no bar. Observability (ADR 0054) covers what they were for, so ADR 0059's section 5 is dropped: `status-text`, `Screens.Status_Surface`, the Status event, the action parser and the `bar` command. #1476 and #1477 are not planned.

## Consequences

- **Scripts are typed before they run.** A mistake Scheme would show when a procedure ran is a compile error at load, or a failed `Find`. Trying each layout is left to check the places.
- **Layouts and keys are faster:** about 2.5 ms for a layout and 1 ms for a key, against Raven's 3 to 6 ms and 3 ms, measured the same way.
- **Trellis grows by about 30 MB,** the Leander handle with the installed scripts, against Raven's 2 MB. After a few reloads it is about 35 MB, since the old handle is kept while the new one loads. This is the main cost (#1505).
- **Loading takes longer than Raven's:** 4 to 5 seconds when trellis starts, and 1 to 2 seconds at a reload, on Rose under QEMU (#1505). A reload holds the display while it compiles. A takeover takes about as long as a start, since the new version loads the scripts before the handover commits: 3.2 seconds against 3.4, with one small script, in the display self test (#1478). The library's modules are already compiled, and blancolioni/leander#290 is about the rest.
- **The scripts read like xmonad's configuration,** in its own language, though without its multi-parameter classes, existential types or `Typeable` (#1505).
- **Trellis loses Raven** and gains Leander and Skit.
- **A user's Scheme scripts stop working** at the switch, and are reported (section 5).
- **The boundary is one Haskell module,** `Trellis.Host`. Its Ada side is generated, so it can't drift from what the scripts are checked against.
- **#1478 gets smaller:** no kept values, and no change to the handover's format.
- **blancolioni/leander#281 isn't needed,** since nothing calls back into trellis. blancolioni/leander#280 is.

## Alternatives considered

- **Keep Raven.** It is smaller, and loads faster. But a script's mistakes are found only when it runs, and xmonad, the model, is configured in Haskell. ADR 0059 chose Leander as the later engine for that.
- **Leander, with trellis's procedures and actions bound as foreign functions,** as ADR 0059 section 10 first said. The scripts would read the state with `foreign import skit` functions and act by calling them. But a foreign call in pure code may be shared, so it can't be relied on to read the state again, and actions would need foreign functions with a unit result (blancolioni/leander#281). Passing the state in and the actions out needs neither, and is how xmonad's layouts and key bindings already work.
- **Both engines,** chosen by each leaf. Trellis would carry Raven and Leander, about 22 MB, and two of every boundary.
- **A binding written by hand** over `Leander.Calls`. It would work, but nothing would keep it in step with what the scripts are checked against.

## Open questions

- **How long loading takes on Rose:** answered by #1505's measurements (Consequences). A reload of 1 to 2 seconds doesn't need Leander's reload beside a running handle (blancolioni/leander#194). A start of 4 to 5 seconds is blancolioni/leander#290.
- **The defaults of `scripts/budget` and `scripts/heap`:** answered in section 6.
- **A REPL on trellis's handle,** as ADR 0059 leaves open, would now be a Leander one.

## Implementation

1. Rose pins Leander with foreign exports, `Leander.Calls` and `--ada-binding` (Leander's ADR 0004).
2. In Leander: module sources supplied by the host (blancolioni/leander#280).
3. `Trellis.Host` and `Trellis` in Leander's library, and the binding generated from `Trellis.Host` when Rose is built, by the host Leander the build already has (`host-leander`).
4. `Trellis_Scripts` on Leander: loading the leaves, finding the exports, `Lay_Out`, `On_Key`, the budget, the errors and the trial of layouts, with its host tests.
5. The installed scripts in Haskell, from #1505's port, and Raven out of trellis. Measuring the start, a reload, a call and the memory on Rose, for section 6's defaults; the book's display chapter; test-screen.
6. #1478 without kept values. #1476 and #1477 are not planned (section 9).
