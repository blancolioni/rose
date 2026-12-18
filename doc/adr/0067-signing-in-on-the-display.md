# 67. Signing in on the display

- **Status:** Accepted
- **Date:** 2026-12-16
- **Related:** #1679 (this decision), project 54 (Display server), [ADR 0018](0018-credentials-after-restore.md) (the lock after a restore, #507), [ADR 0022](0022-display-server.md) (the display server), [ADR 0051](0051-display-configuration.md) (display configuration, the background), [ADR 0052](0052-launch-arguments-by-name.md) (launch arguments by name), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0062](0062-library-roles.md) (library roles), [ADR 0066](0066-user-interfaces-in-html-and-css.md) (user interfaces in HTML and CSS, #1668), #526 (the supervisor), #655 (switching to the display server)
- **Amends:** [ADR 0022](0022-display-server.md), section 1 (console mode is what is installed), and [ADR 0018](0018-credentials-after-restore.md), section 5 (how the lock is built)
- **Amended by:** #1703, where nothing locks the display during the install itself: it locks when the supervisor asks for the sign-in surface with no session set (section 2); and #1715, where signing in opens no terminal: signing in on the display takes the console's own window away, and Shift+Ctrl+Alt+Q or `sign-out` signs out (sections 2 and 5)

## Context

With a framebuffer, Rose installs in console mode (ADR 0022, section 1): `surface-console` holds the screen's surface and draws text on it. The display server, trellis, runs only after someone types Ctrl+Alt+D in a session. Nothing records the mode. A checkpoint saves whoever holds the screen's surface, and every later boot is a restore, so a restore comes back in the mode that was saved.

So a system always shows a text login first. A user who works in graphical mode signs in at a text prompt, then types Ctrl+Alt+D.

A restore in graphical mode shows the lock (ADR 0018, section 5):

- **The console's own surface is trellis's lock surface.** The console asks trellis's `Display_Lock` for it with `Create_Lock_Surface`, and keeps its terminal windows on it, as any surface of trellis's.
- **At a restore, trellis shows only the lock surface,** and gives it every key and the pointer. The surface is a tile, so it fills the screen. `Create_Lock_Surface` takes a width and a height, and trellis ignores them.
- **The console draws the lock's screen on it as text,** and `login`, launched by `lock` on the console's lock terminal, asks for the password there.

Who signs in, and where:

- **With no session,** the supervisor launches `login` on the console's terminal (#526). `login` is transient, and completes with the user.
- **With a session, at a restore,** `lock` launches `login` with the session's user's name on the lock's terminal, and unlocks the console when it completes. The console unlocks trellis.
- **`login` knows only terminals.** Its one place to read keys is `Screens.Console`.

ADR 0066 gives programs a way to build a window: a page in HTML and CSS, loaded by `Rose.UI` into a tree of controls.

## Decision

### 1. With a framebuffer, Rose installs in graphical mode

- **The console starts trellis at install,** when init gives it the display settings (ADR 0051, section 4). That is before init launches `lock` and the supervisor, so the first prompt is on the display. It is what Ctrl+Alt+D does now: trellis runs on the screen's surface, in the console's bank tree, and the console moves onto a surface of trellis's.
- **There is still no setting.** ADR 0022, section 1 said console mode would stay the default "until the display server is in everyday use". With a framebuffer, it now is. Without one (the GRUB menu's text mode entry, or hardware with none), `vga-console` runs, and nothing here changes.
- **Ctrl+Alt+D still changes the mode during a session,** both ways. A checkpoint still saves the mode, and a restore still comes back in it.
- **If trellis fails to start,** the console stays on the screen's surface, as it does now when Ctrl+Alt+D fails, and the prompt is the text one.

### 2. One sign-in surface, over the background

The lock surface becomes the *sign-in surface*. It is a surface of its own, not the console's, and it is shown whenever someone must sign in.

- **Trellis draws it centred on the root, at the size it was asked for,** over the background (ADR 0051), and draws nothing else: no tiles, and no toolbar (ADR 0058). `Create_Lock_Surface`'s width and height are no longer ignored. A size larger than the root is cut to the root.
- **The display is *locked* while the sign-in surface is shown.** As now, the surface gets every key and the pointer, and trellis's key bindings do nothing.
- **The display locks:**
  - at a restore, as now;
  - when a session ends (`End_Session`), and while no session is set, so the first sign-in after the install is locked too.

  Amended by #1703. Locking whenever no session is set would lock the display during the install itself, and hide the install's messages behind an empty sign-in surface. So the console locks it when the supervisor asks for the sign-in surface with no session set, which it does only to launch `login`, and when a session ends. A restore with no session stays locked for the supervisor's sign-in.
- **The display unlocks** when the console is unlocked (`Console_Lock.Unlock`, as now), and when a session starts (`Start_Session`). Either way, the focus goes back to the window that had it.
- **The console's own surface becomes an ordinary window,** a tile like any other, and stops being the lock surface. Its text lock screen is shown only in console mode.

  Amended by #1715. With the console's own window shown, every sign-in opened a terminal. Now signing in on the display takes the console's own window away: at `Start_Session` it releases it, and is on no surface, while `prompt` still runs on its terminal, which Ctrl+Alt+D shows in text mode. At `End_Session` it asks for it again, behind the sign-in page, so that an install can be followed, and Ctrl+Alt+D onto the display always brings it, since the user is taking the console's terminal there. What opens at sign-in is the user's: the start script (ADR 0051, section 6), and later per-user trellis configuration (#1716). Without its window the console can't see keys, so trellis binds Ctrl+Alt+D and signals the console (`Display.Notify_Text_Mode`), and signs out with Shift+Ctrl+Alt+Q (`Display.Notify_Sign_Out`); Ctrl+Alt+Q without Shift still reloads. Petal's `sign-out` signs out from any of the session's terminals through the session's opener, a `Screens.Session_Opener`. Either way the console ends its terminal's input, and `prompt` ends the session as at `logout`.
- **The size comes from the display settings,** in ADR 0051, section 2's table:

  | Path | Value | When missing |
  |---|---|---|
  | `sign-in/width` | pixels | 480 |
  | `sign-in/height` | pixels | 240 |

  The installed defaults go in `//library/display/settings`, as the toolbar's do.

### 3. The console holds the sign-in surface, and gives it to whoever runs `login`

- **The console makes the sign-in surface** with `Create_Lock_Surface` when it starts trellis, and keeps it while trellis runs. Only the console holds `Display_Lock`, as now.
- **`lock` gets it from the console's lock.** `Screens.Console_Lock` gains a function `Sign_In_Surface`, which gives the sign-in surface, or the null cap in console mode. `lock` asks for it each time it launches `login`, since the mode can change between restores.
- **The supervisor gets it from the console.** `Screens.Session_Console` gains the same function, for the sign-in with no session. The supervisor already holds that interface, and already launches `login`.
- **These interfaces change in 0.5.0,** which is a fresh install with no updates from 0.4.x, so the change needs no descendant interfaces (ADR 0058's way). If this lands after 0.5.0 is released, `Console_Lock` and `Session_Console` gain descendants instead.
- **Nothing else gets the surface.** A session's programs can't draw on it, read its keys, or see what is typed into it.

### 4. `login` draws the prompt

- **`login` gains an argument, `Sign_In : in Screens.Surface`,** which is null unless it is given (ADR 0052). With a surface, `login` shows its page on it; without one, it asks at the terminal, as now. `lock` and the supervisor pass the surface when the console gives them one.
- **The page is a `Rose.UI` page** (ADR 0066), with a user name field, a password field, a button, and a line for messages. In lock mode (`User_Name` given), the user name is shown and can't be changed. A wrong password says so on the message line, and `login` waits 3 seconds before it takes the next, as at the terminal.
- **The password field shows a dot for each character,** never the character. The surface's buffer is shared memory, which a checkpoint saves with trellis (ADR 0022, section 6). So the buffer never holds the password's characters, and when `login` completes, it clears both fields and draws the page again before it returns, so that not even the password's length is left on the surface. As ADR 0018 requires of `login`'s own memory, nothing of the password reaches a checkpoint.
- **The page and its stylesheet are installed with `login`,** in its package's library directory, and the default stylesheet comes from `UI.Html_Library` (ADR 0066, section 5). A system's sign-in can be restyled by changing those files.
- **`lock` and the supervisor bind `login`'s library roles,** as every launcher must (ADR 0062, section 3). Init gives each of them the library's directory read-only, as petal and the console hold it.
- **`login` stays transient** (#524). Its launcher's call to it fails at a restore, and it is launched again, as now. The surface isn't `login`'s, so it stays, and the new `login` draws its page on it again.

### 5. What is shown, and when

| State | Console mode | Graphical mode |
|---|---|---|
| After the install | text prompt | background, sign-in page |
| Signed in | the session's terminal | the background, and the windows the session opens (amended by #1715) |
| After a sign-out | text prompt | background, sign-in page |
| Restore, no session | text prompt | background, sign-in page |
| Restore, with a session | text lock prompt | background, sign-in page for the session's user |

### 6. Tests

- **The boot tests that use the text mode entry** (test-boot, test-clock, the restore tests, install) are unchanged.
- **test-screen boots the default entry,** which is now graphical from the start. Its harness signs in on the page: it waits for the page, types the user name, Tab, the password and Return, and waits for the page to go. `scripts/fb-text.py` reads the page's text, because `Rose.UI` draws it in the same font as the console. `qemu-test-lib.sh`'s `log_in` and `unlock` learn both prompts.
- **`Rose.UI`'s host tests** check the page's layout and its fields without a display.

## Consequences

- **Rose starts on the display,** with the background and a sign-in window, whenever it has a framebuffer.
- **The prompt waits for ADR 0066.** The graphical sign-in needs `Rose.UI`'s controls and input (#1675) and its default stylesheet (#1676). Until then, section 1 alone would put a text prompt in a tile on the display. So sections 1 and 2 land together with section 4.
- **`login` is the first program on `Rose.UI`,** and one that every user sees. It links the library, and its page is the first that the default stylesheet must make look right.
- **The text console is a window during a session,** and no longer where the lock is shown in graphical mode.
- **Trellis has a third kind of placement,** after tiles and the toolbar: one surface, centred, alone over the background.
- **Two more processes read the library,** `lock` and the supervisor, to launch `login`.
- **The sign-in surface is the console's,** so a fault in `login` can't take it away, and a new `login` reuses it.

## Alternatives considered

- **A setting for the mode at install,** such as a `display/mode` leaf. With a framebuffer the display server is the better place to start, and text mode is one Ctrl+Alt+D away, or one GRUB entry for a system without a display. A setting would be a choice nobody needs to make.
- **The console draws the graphical prompt,** as it draws the text lock screen now. The console would read the password, and ADR 0018 keeps credentials out of the console.
- **Trellis draws the prompt.** Trellis would need `Auth`, and a display server would hold users' passwords.
- **`login` asks trellis for a surface of its own.** Then `login`, a transient command any launcher can run, would need a way to make a surface that the display shows above everything and that takes every key. Only the console holds `Display_Lock`, and it should stay so.
- **A text prompt in a centred surface,** drawn by the console with the text console's cells, until `Rose.UI` exists. It would ship sooner, but it is a third prompt to build, keep and test, and it is replaced as soon as `Rose.UI` lands.
- **Drawing the prompt with `Rose.Drawing` directly in `login`.** `login` would carry its own text fields, focus and caret, which `Rose.UI` provides and would then replace.
- **Ending the session at a restore, so that there is only one prompt.** ADR 0018 rejected this: every reboot would end every user's work.

## Open questions

- **Changing mode at the sign-in.** While the display is locked, Ctrl+Alt+D goes to `login`, not to the console. A way back to text at the prompt, for a broken page or a user who prefers it, could be a button on the page or a key that trellis passes to the console even while locked.
- **More on the page:** the machine's name, the time, a choice of user. Each is a field the page can grow; none is needed to sign in.
- **A user's own background at the sign-in.** Per-user settings (#1326) can't apply before anyone is signed in. At the lock, the session's user is known, and the user's background could be shown.
- **A page that fails.** A `login` whose page won't load fails at every launch, and the display stays locked. A fallback to the terminal prompt after a failure would need the console to show its own surface while locked.

## Implementation

1. Trellis: the centred sign-in surface over the background (`Create_Lock_Surface`'s size), drawn alone, with the toolbar hidden; locking at `End_Session`, unlocking at `Start_Session` through the console; the `sign-in/` settings and their defaults. Host tests in `make test-surfaces`.
2. The console: start trellis when given the display settings at install; make the sign-in surface; `Sign_In_Surface` on `Console_Lock` and `Session_Console`; its own surface an ordinary window.
3. `login`: the `Sign_In` argument, the page and its stylesheet, the dots and the clearing. Needs #1675 and #1676.
4. `lock` and the supervisor: pass the sign-in surface to `login`, and bind its library roles; init gives them the library.
5. Tests: test-screen and `qemu-test-lib.sh` sign in on the page (section 6).
6. The book: the display chapter and signing in, and ADR 0022 and ADR 0018's amendments.
