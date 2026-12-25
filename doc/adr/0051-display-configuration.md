# 51. Display configuration: the background is trellis's, what starts is the user's

- **Status:** Accepted
- **Date:** 2026-12-01, accepted 2026-12-06
- **Related:** #705 (this decision), project 54 (Display server), [ADR 0022](0022-display-server.md) (the display server, and its #586 and #1270 amendments), [ADR 0029](0029-installed-capabilities.md) (installed capabilities), [ADR 0040](0040-package-state.md) (package state), [ADR 0042](0042-configuration-as-a-tree.md) (configuration as a tree), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0052](0052-launch-arguments-by-name.md) (launch arguments by name, which petal's startup argument needs), #731 (the configuration server), #732 (the `Rose.Configuration` library), #587 (display tests)
- **Amended by:** [ADR 0068](0068-a-users-own-display.md), where a user can override every leaf of the settings but four, not only the background; the console finds the overrides itself and gives them with `Screens.Display.Set_Overrides`, with no `Session_Console.Set_Display_Settings` and no `Screens.Display_Settings`; and Ctrl+Alt+Q applies a change at once (section 5); and where a user's own layouts and key bindings are scripts in those settings, except three chords that trellis keeps (section 7); and [ADR 0077](0077-installing-packages.md), section 1 (#2246), where the defaults move into trellis's package once trellis is one (#2081), so that a display installed later has them (section 4)

## Context

#705 asks for a configuration directory for the display. It sketches a `display.yaml` with two settings, and an image copied from the ISO:

```yaml
background: rose-splash.png
launch-commands:
  - rose_clock
  - rose_terminal
```

ADR 0042 took the display server as its first example. It gives trellis a configuration `Tree`, with the background as a leaf, and a `launch/` branch of `Launch` caps held by a configuration server (#731).

Since ADR 0042, the display has changed in ways that affect both settings.

- **Every window belongs to a session.** Since #586, trellis opens nothing. It signals the console, and the console launches `window-terminal` with a petal session of the user signed in at the console. With nobody signed in, no window opens. Since #1270, a session can also ask for a window with the `terminal` command.
- **Trellis belongs to the console.** The console launches trellis (Ctrl+Alt+D), in a bank below its own, and gives it its root surface. Trellis exists before anyone signs in, and outlives each session.

What exists today:

- **Trellis has no settings.** Where no window is, it draws X's 4 by 4 black and white weave. Its cursor is built in. `scripts/png-to-cursor.py` converts a PNG at build time.
- **Rose has no image decoder.** Nothing in Rose reads PNG or any other image format.
- **`//library` exists** (ADR 0050). It holds read-only content that comes with Rose. Only the installer writes it, from install-list lines in the category `library`.
- **Package state exists** (ADR 0040). Petal binds the `Package_State` role to `home/package-state/<package>`.
- **Petal runs a startup file.** At the start of a session, it runs each line of `.petalrc` in the user's home.
- **Petal can't take a new argument.** It already receives the 16 caps that a launch carries, and its launchers send its caps by position. ADR 0052 changes this.
- **GRUB draws a rose.** The installed system's boot menu is drawn over `boot/iso/images/rose-splash.png`. This is a 1024×768 photograph of a Precious Platinum rose, released under CC0.
- **These do not exist yet:**
  - the `Rose.Configuration` library (#732);
  - the configuration server (#731);
  - installed arguments (ADR 0029, section 2).

## Decision

### 1. Two settings, two owners

#705's two settings belong to different processes, so each gets its own mechanism.

- **The background is trellis's.** It is how the display looks, whoever is signed in. It is data, and trellis reads it from a `Tree` (ADR 0042).
- **What starts on the display is the user's.** These are the user's programs. They run with the user's authority, in the user's session. Trellis's configuration never names them.

Neither setting needs a file format. The tree is the structure, and a leaf holds one value (ADR 0042, section 3). There is no `display.yaml`.

### 2. Trellis takes a `Settings` tree

```ada
Settings : in Common.Tree
  with Help => "how the display looks: its background";
```

Trellis reads the following leaves. Paths are relative to the tree it is given.

| Path | Value | When missing |
|---|---|---|
| `background/colour` | `#rrggbb` | the weave |
| `background/image` | an image (section 3) | no image |
| `background/placement` | `centre`, `tile` or `fill` | `centre` |

- **The colour fills the screen first,** and the image is drawn over it. With neither leaf, trellis draws the weave as it does today.
- **The placement settings:**
  - `centre` puts the image in the middle of the root surface, at its own size. If the image is larger, its edges are cut off.
  - `tile` repeats the image from the top left corner.
  - `fill` scales the image to cover the root surface, keeping its shape, and cuts off whatever overhangs.
- **The gutters show the background,** as they do now.
- **A bad setting never stops trellis.** If a leaf is missing, can't be read or doesn't parse, trellis uses the default for that leaf. A leaf that is there but can't be used also gets a line on trellis's standard output, with the leaf's path and the reason. Trellis has no standard output yet, so the line goes nowhere until it has one, for example from ADR 0054's observability work. Trellis isn't given a trace cap for this alone.
- **Trellis composes the background once,** into a buffer the size of the root surface, in its own bank. It does this at start and when its settings change (section 5). `Draw_Background` then copies from that buffer. The buffer costs as much memory as one full-screen window: about 3 MB at 1024×768.
- **A restore needs nothing new.** The composed buffer is ordinary memory, so a checkpoint saves it with trellis's other pages.

### 3. Images are QOI

- **A background image is a QOI file** ("Quite OK Image" format). QOI is lossless, and its files are about the size of a PNG's. It needs no decompressor: the decoder is about a page of code, and it reads the image once, front to back.
- **The decoder is a library, `Rose.Images.QOI`.** It decodes into 32-bit pixels in a surface's XRGB order, with alpha in the X byte, so that trellis can draw an image that has transparent parts over the background colour. It gives the image back one row at a time, so trellis never holds the whole decoded image: centre, tile and fill can each be drawn row by row, and a 4096 by 4096 image would take 64 MB. Like trellis's layout, it is tested on the host.
- **The decoder refuses an image larger than 4096 by 4096.** It also refuses an image whose data ends early. In both cases trellis uses the default (section 2).
- **PNG is converted at build time.** A script, `scripts/png-to-qoi.py`, does this, beside `png-to-cursor.py`. A user who has a PNG converts it on the host, until Rose can decode PNG itself.
- **The GRUB splash is 1.41 MB as QOI,** compared with 1.07 MB as PNG and 3.1 MB as raw pixels.

### 4. Defaults are in `//library/display`

Amended by [ADR 0077](0077-installing-packages.md), section 1 (#2246): when trellis becomes a package (#2081), its defaults are files in its package's library, and what trellis is given is the system's settings over them, leaf by leaf. Until then they are where this section puts them.

- **The installer copies the default settings into `library/display/settings`,** from install-list lines in the category `library` (ADR 0050). Each leaf is a file:
  - `display/settings/background/image`: GRUB's splash, `boot/iso/images/rose-splash.png`, converted to QOI at build time. The boot menu and the display then show the same rose.
  - `display/settings/background/colour`: black, which shows where the image doesn't reach.
  - `display/settings/background/placement`: `fill`, so that the rose covers a screen of any size.
  - `display/README`: the photograph's credit and licence, taken from `boot/iso/images/README`.
- **Init gives the console a cap to `library/display/settings`,** narrowed to `Tree`. The console passes it to trellis as `Settings`, at each Ctrl+Alt+D. Init does this, because it makes the library: once the library exists, it calls a new `Surface_Console` operation, `Set_Display_Settings`, on the console's interface, which init already holds for the supervisor. If the install copied no settings, init says so, the console gives trellis none, and trellis draws its weave. The VGA console has no display server, and isn't told.
- **Every user can read the defaults,** as `//library/display/settings`. Nobody can change them, because the library is read-only.
- **The default is data only,** so ADR 0042's rule for installed configuration (section 5) holds.
- **When installed arguments exist (ADR 0029),** trellis can bind its defaults itself with `Installed => "settings"`. The console would then stop passing them.

### 5. A user's own background, while they are signed in

Amended by [ADR 0068](0068-a-users-own-display.md). A user overrides every leaf but four, not only the background. The console, which holds the user's `User` cap for the start script, finds the overrides at sign-in on the display and at each Ctrl+Alt+D, and gives them to trellis with `Screens.Display.Set_Overrides`; the supervisor doesn't change. Ctrl+Alt+Q applies a change at once. The section below is as first written.

The defaults are the same for everyone. A user who wants something else overrides them, as ADR 0042, section 7, describes.

- **The overrides are in `home/package-state/display/settings/`,** and have the same shape as the defaults. To set an image, a user copies a QOI file to `//home/package-state/display/settings/background/image`. To set a colour, they write a one-line file to `.../background/colour`.
- **The supervisor hands them over when the session starts.** It finds `package-state/display/settings` in the user's home and gives it to the console, with a new `Session_Console` operation:

  ```ada
  procedure Set_Display_Settings (Settings : interface Common.Tree);
  ```

  If the user has no overrides, the supervisor makes nothing and sends nothing.
- **The console gives the overrides to trellis.** It does this with a new trellis interface, `Screens.Display_Settings`, which has one operation:

  ```ada
  procedure Set_Overrides (Overrides : interface Common.Tree);
  ```

  Trellis looks each path up in the overrides first and then in its `Settings`, leaf by leaf (#732), and composes the background again. A null tree removes the overrides.
- **At `End_Session` the console calls `Set_Overrides` with a null tree,** so the next person at the console sees the defaults. This happens before the console rescinds the session's `Window_Opener`.
- **A change takes effect at the next sign-in or Ctrl+Alt+D.** A command that applies a change at once can be added later, through the session's `Window_Service`.

### 6. What starts on the display is a petal script in the user's home

- **There is no launch list in trellis's settings, and no `Launch` caps in its tree.** Trellis can't give a program the user's caps, and the console shouldn't hold launch caps for the user's programs. Since #586, every window opens through a session, and this keeps it that way.
- **The script is `home/package-state/display/start`.** It is a file of petal command lines, run in order:

  ```
  terminal
  terminal
  ```

  The console runs it when the user's session reaches the display:
  - when the user signs in while the console is on the display; or
  - when Ctrl+Alt+D moves the console onto the display while someone is signed in.

  It doesn't run after a restore, because the windows come back with the checkpoint.
- **Petal runs it, as it runs `.petalrc`.** Petal gains two arguments. Both have defaults, so launchers that don't know them still work (ADR 0052, section 5):

  ```ada
  Startup : in String := ".petalrc"
    with Help => "the file in the user's home to run first";
  Interactive : in Boolean := True
    with Help => "whether to read commands from the terminal after it";
  ```

  `session` gains the same two, and passes them to petal.
- **The script runs in a session with no window of its own.** The console launches `session` for the signed-in user, as `window-terminal` does for a window, with the console's terminal and no window. It passes `Startup => "package-state/display/start"` and `Interactive => False`. Petal runs the file and ends, and so does `session`. If the user has no such file, nothing runs.
- **The script can do only what the user could type.** A line that fails is reported on the console, as it would be at the prompt.
- **Graphical programs, such as a clock or a paint program, need a surface.** Today a session can open only a terminal window. A way for a command to get a surface of its own is a separate decision. Until there is one, the script can open terminals and run commands.

### 7. What isn't configured

Amended by [ADR 0068](0068-a-users-own-display.md). The layouts and the key bindings are scripts in the settings ([ADR 0059](0059-scripted-layouts.md), [ADR 0065](0065-trellis-scripts-in-haskell.md)), and a user can override them. Three chords stay trellis's own: Shift+Ctrl+Alt+Q, Ctrl+Alt+Q and Ctrl+Alt+D.

- **The layout.** A checkpoint saves the tiles and their windows, and a restore brings them back.
- **The key chords.** ADR 0022 fixes them so that the display can always be used with the keyboard alone.
- **The cursor.** It stays built in.
- **The resolution.** GRUB sets it, and Rose can't change it.

## Implementation

1. `Rose.Images.QOI`, with host tests, and `scripts/png-to-qoi.py`. The default image is built with the library lines, in item 4.
2. The read side of `Rose.Configuration` (#732): `Get_String` with a default, the colour getter, `Get_Reader`, and lookup through a list of trees.
3. Trellis's `Settings` argument and the background: colour, image and placement. The placement arithmetic goes in a unit with no I/O, tested on the host as `trellis_layout` is.
4. The default image, the library lines for `display/settings`, init's `Set_Display_Settings` call to the console, and the console passing the settings to trellis.
5. Overrides: `Session_Console.Set_Display_Settings`, the supervisor's lookup, `Screens.Display_Settings`, and the reset at `End_Session`.
6. The `start` script: petal's and `session`'s `Startup` and `Interactive` arguments, and the console running the script (section 6). This waits for ADR 0052 (#1324).
7. Tests:
   - test-screen checks a pixel of the background image in a screendump (#587). This waits until the background shows in more than a gutter, for example when windows can be moved and resized: today the windows cover the screen, and the background is a strip 4 pixels wide;
   - test-boot checks that a broken image and an unknown placement take their defaults: the colour, with no image.
8. Docs:
   - the display chapter, with #705 removed from "Not Yet";
   - an amendment to ADR 0022;
   - a note in ADR 0042, section 4, that the display's `launch/` example is replaced by section 6.

Items 1 to 4 make a useful first step, the installed background, on their own. Items 5 and 6 are separate issues, #1326 and #1327.

## Consequences

- **Rose's display shows a rose by default,** and each user can choose their own background without changing anyone else's.
- **Trellis gains a parser.** The process that holds every surface reads images that a user supplies. The decoder is small, written in Ada with its checks on, and bounded in size, and if it fails trellis shows the weave.
- **No configuration server is needed for the display.** Everything here is data. #731 stays for configuration that holds caps.
- **ADR 0042's `launch/` example no longer applies to the display.** Launching from a configuration with caps is still possible for other programs. The display doesn't use it, because its windows belong to sessions.
- **The console gets one more cap from the installer.** 0.5.0 is a fresh install (ADR 0031, as amended by #1303), so no update has to deliver it to a running console.
- **The supervisor reads the user's home at sign-in.** It already holds it in order to launch petal.

## Alternatives considered

- **A `display.yaml`, as #705 sketched.** Trellis would need a YAML parser, and a file can't hold a cap. ADR 0042 rejected file formats for configuration for these reasons.
- **A launch list in trellis's configuration, with `Launch` caps** (ADR 0042's example). Whoever builds trellis's tree would need launch caps for the user's programs, and the programs would run without the user's session.
- **Decoding PNG in trellis.** PNG needs inflate as well as the format itself, which means more code than QOI in the process that holds every surface. PNG can come later as a library for other programs.
- **Raw pixels on disk.** These need no parser, but a 1024×768 image is 3 MB, and every resolution needs its own file.
- **Decoding in the user's own process.** For example, a command could decode the image and hand trellis the pixels in a shared region. Trellis would then never parse anything a user wrote. This is safer, but it needs a command and a region for each change, and the defaults would need a decoder too. If parsing in trellis proves to be a problem, this is the way out.
- **Making the background a user setting only.** Without a signed-in user there would be no background, and the defaults would have nowhere to live.

## Open questions

- **A command to apply a change at once** (section 5).

## Follow-up work

- #705: items 1 to 4.
- #1324: launch arguments by name (ADR 0052), which the `start` script needs.
- #1326: the user overrides (section 5).
- #1327: the `start` script (section 6), after #1324.
- A new issue for a surface for a graphical command (section 6), which the clock and the paint program need.
- #732: the read side first, as item 2.
