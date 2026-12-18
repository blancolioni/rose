# 22. A display server on the framebuffer

- **Status:** Accepted
- **Date:** 2026-10-31
- **Related:** #578 (this decision), project 54 (the implementation), [ADR 0004](0004-restore-notification.md) (restore notification), [ADR 0005](0005-persistent-console.md) (the persistent console), [ADR 0006](0006-signals.md) (signals), [ADR 0013](0013-typed-streams.md) (typed streams), [ADR 0014](0014-banks.md) (banks)
- **Amended by:** #653, where a holder that is a server is told of its surface's events by a signal, and reads them without waiting (section 2); #654, where the early messages are replayed on the screen when the console starts (section 1); #588, where the wheel is an event of its own (sections 4 and 7); #586, where a terminal in a new window is the same user's session; #1270, where a session asks for a window with the console's Window_Opener; #1330, where a command draws on a surface of its own, which petal opens for it (after #1270's amendment); #705, where the background comes from the display's settings (section 5, ADR 0051); #1479, where trellis serves 64 surfaces and a session has 64 windows (after the #1270 and #1330 amendments); [ADR 0067](0067-signing-in-on-the-display.md), where Rose installs on the display whenever it has a framebuffer (section 1)

## Context

Rose's only display is the VGA text page. `vga-console` owns it, keeps a copy of the screen, reads the keyboard and is the line discipline (ADR 0005). That is enough for a shell, and it can't show anything else.

A graphics display needs a linear framebuffer, which raises the question of who may draw on it. The usual answers don't fit:

- **X assumes ambient authority.** Any client can read another client's window, capture the keyboard and inject input. Running it would mean one sandbox around the whole thing, or giving up what the capability model is for.
- **Wayland and Nano-X need a POSIX layer** (sockets, `mmap`, `select`) that Rose doesn't have, and Wayland assumes a GPU and `dmabuf`.
- **Rose is getting a pointer,** so the design has to route pointer input as safely as keys. X sends it to whoever asks.

What Rose does have is the means to build the right thing directly: caps for device memory (`device-page`, ADR 0005), typed streams (ADR 0013), shared memory through the memory server, and restore (ADR 0004). A pointer is one more input device, like the keyboard.

## Decision

### 1. The screen is a surface, with one holder

The boot code asks GRUB for a 32-bit graphics mode on every boot, and passes the framebuffer's address, pitch and size on to init (#582). Because the boot always gives the same kind of screen, a checkpoint always restores onto one.

**A `screen` driver owns the hardware.** It is installed like the other drivers, and its `.driver` file asks for the framebuffer, which init fills in from the boot. It also takes the keyboard's input and the pointer's stream (sections 3 and 4). No other process holds a cap to the framebuffer, the keyboard or the pointer. The driver gives out one *surface* for the whole screen, with the same interface as the surfaces that the display server gives its clients (section 2):

- **its buffer** is ordinary memory, shared with the surface's holder;
- **`Damage`** copies a region of the buffer to the framebuffer, converting the format if it differs;
- **its event stream** carries the keys and the pointer's events.

**The screen surface has one holder at a time: the console or the display server.**

- **Console mode:** the console holds the screen surface. It is the successor to `vga-console`, and it draws its text into the surface with a bitmap font, and keeps the line discipline and its copy of the screen (ADR 0005). It takes its keys from the surface's event stream and ignores the pointer's events. No display server runs (#653).
- **Graphical mode:** the display server holds the screen surface, and the console holds a surface that the display server gave it. Petal and everything else that writes to the console keep their caps to it, and only the surface under the console changes.

**Switching hands the cap over** (#655). To change to graphical mode, the console starts the display server with the screen surface, and asks it for a surface of its own. To change back, the display server gives the screen surface back to the console and stops. Nothing else is restarted, and the choice isn't stored anywhere: a checkpoint saves whoever holds the screen surface, and a restore brings them back. Console mode is what is installed, and it stays the default until the display server is in everyday use.

**If GRUB offers no framebuffer, Rose boots to the standard console.** There is no `screen` driver and no display server, and the console runs on the VGA text page, as `vga-console` does today. A system that had a framebuffer at an earlier boot and has none now is not handled here (see the open questions).

**Before the console has the screen,** nothing draws on it. The kernel's status line and the boot console write to the VGA text page, which isn't on the screen when there is a framebuffer. So with a framebuffer the status line goes, and the early messages go to the serial port only (#654).

Amended by #654. The early messages are on the screen too, once the console has it:

- **The kernel** reads the boot loader's framebuffer tag. With a graphics framebuffer it doesn't draw the status line, and writes its messages to the serial port only, as it already does.
- **The boot console** reads the same tag, through a boot tag cap from init. With a framebuffer, it writes to the serial port instead of the VGA text page, and keeps a copy of the last 16 KB it wrote, which is more than a 128 by 48 screen shows.
- **When init hands the boot console's output over** to the persistent console (`Output_Redirect`), the boot console first writes its copy there. If the copy overflowed, it starts with a line that says earlier output was dropped.
- **The screen is blank** only from GRUB until `surface-console` starts, which is one of the first programs installed, after `exec`, `keyboard` and `screen`. `surface-console` starts with a clear screen, and the copy is drawn on it.
- **Without a framebuffer, nothing changes.** The status line and the boot console stay on the VGA text page, and `vga-console` takes the screen over as it finds it (ADR 0005), so there is no copy.
- **A restore discards the boot console's output,** as it does in text mode, so nothing is replayed over the restored screen.

**The server draws on a root surface.** It is written against one surface, which it draws into and takes its input from, and that surface has the same interface as the ones it gives to its clients (section 2). On the hardware, the root is the screen surface. A display server can also be given a surface from another display server, and then it draws into that. Either way, it takes keys and pointer events from the root surface's event stream, so it works the same way on the screen and nested. Running on another display server's surface is nesting. The nested server has a *virtual* pointer: its position is the one in the pointer events that arrive on the root surface, in that surface's coordinates, so it always sits where the parent's pointer is, relative to the surface. The nested server doesn't draw a cursor, because the parent draws the only one. A cursor-shape request from a nested client is passed up to the parent through the root surface, like any other client's. Nesting gives:

- **Headless tests** (#587): a surface backed by plain memory, with scripted events, stands in for the screen.
- **Sandboxing:** the windows of an untrusted client can live in a surface of their own. The client sees a screen, and the parent sees one surface.

### 2. Clients draw into surfaces

A client asks the display server for a *surface* and gets a cap to it. A surface is:

- **A pixel buffer**, always 32-bit XRGB, in memory that the client and the server both map. The client draws into it with whatever it likes (the drawing library, #579). The `screen` driver converts if the framebuffer's format differs (section 1).
- **`Damage (X, Y, Width, Height)`**, a call by which the client says that it has changed a region. The server copies that region to the screen. A surface that never calls it is never redrawn after the first time.
- **An event stream** (ADR 0013), from the server to the client. It carries key events, pointer events (section 4), a change of focus, and a change of size. After a size change the client asks the surface for its buffer again.

Amended by #653. A holder that is itself a server, such as the console, or the display server on its root surface, can't wait in a `Read` of the event stream: it has requests to serve. Nor can the surface call it with each event, since IPC is a rendezvous. The holder would be calling the surface with `Damage` while the surface calls it with a key, and each would wait for the other. So:

- **The holder gives the surface a signal cap** (ADR 0006) with `Surface.Notify`. The surface invokes it whenever an event is queued, which never waits, and the holder is told when it next receives.
- **Once a surface has a signal cap, a `Read` of its events never waits.** It returns the events that are ready, or nothing. A signal can come after its events were read, with others in an earlier `Read`, so the holder reads after each signal until a `Read` returns nothing.
- **A holder that isn't a server needn't call `Notify`,** and its `Read` waits for events as before.

A client holds the caps to its own surface, so it can draw only there and can't see another client's pixels. How the buffer is shared depends on banks (ADR 0014). Until they exist, the server creates the buffer with the memory server and gives the client a cap that maps it.

**A window has an environment, and the display server doesn't look inside it.** The environment is a set of caps: the surface, which the display server provides, and whatever else the creator of the window adds (a directory, say). The creator gives the environment to whatever manages the window. That might be a terminal client running petal, a drawing program, or anything else that can use a surface. The display server doesn't know which, and nothing about a surface mentions petal or commands.

### 3. The server owns the keyboard

The display server takes the keys from its root surface's event stream, and sends each key event to the *focused* surface's event stream and to no other. A client that isn't focused receives nothing and has no way to ask for another surface's keys, or for the keyboard itself.

Line editing stays in the client. The display server forwards keys, and doesn't edit lines. A terminal in a window is the console on a surface that the display server gave it (#586).

### 4. The server owns the pointer

A pointer driver (a PS/2 mouse to begin with, #588) gives the `screen` driver a stream of movements and button changes, and they arrive as pointer events on the screen surface. The display server keeps the pointer's position and draws the cursor itself, on top of the composed screen. No client has a cap to the pointer driver. In console mode there is no cursor.

- **A pointer event goes to the surface under the cursor,** in that surface's own coordinates, and to no other. A client never learns where the pointer is outside its surface.
- **A button press on a surface focuses it.** Keys then go to it (section 3).
- **A button held down grabs:** until it is released, the surface where the press began receives the movement, even outside its area, in coordinates clipped to nothing the client could use to find other surfaces. The grab ends on release.
- **The cursor shape is the client's request.** A surface can ask for one of a few shapes from the server, and gets no access to the image.

The pointer is another event in the surface's event stream, so the surface interface doesn't change.

Amended by #588. A wheel turn is an event of its own, not part of the pointer event:

- **A wheel event carries the steps the wheel turned,** positive towards the user, and nothing else. A pointer event carries a position and the buttons, and a wheel turn changes neither, so it has no place in one. Treating the wheel as two more buttons, as X does, would need a press and a release for every step, and would give the steps no sign or size.
- **It goes where a pointer event at the same moment would go:** to the surface under the cursor, or to the surface with the grab, and to no other. It doesn't move focus.
- **It is not combined with movement.** The `screen` driver queues the wheel and the movement as separate events, and the display server forwards each as it comes. A wheel event is never overwritten by a later one, so no steps are lost, while a pointer event with the same buttons as the one queued before it may replace it.
- **A device with no wheel sends none.** A horizontal wheel, or a tilt, would be another kind of event, added the same way.

### 5. Layout is tiled, with the keyboard and the pointer

The server, not the clients, decides where each surface goes. It tiles the screen: one full-screen surface to begin with, then splits. A reserved key chord is handled by the server and never forwarded. It moves focus, splits, closes and swaps tiles (#585). The pointer does the same: a click focuses, and dragging a divider resizes the tiles on either side. A client is told its size in an event and doesn't choose it.

There is no stacking and no overlap to begin with, so the server needs no clipping against other windows, and a client can't cover another. Floating windows are the obvious next step now that there is a pointer, and they belong in a later ADR.

Amended by #585. The tiles are the leaves of a tree of splits:

- **A new surface splits the focused tile** in two, along its longer side, and takes the focus. A tile is never split below 32 pixels in either direction; a surface that would need it is refused.
- **Each split has a share,** which a chord or dragging its divider moves. A button going down on a gutter starts a drag of that divider, which no client is told of; each side keeps at least 32 pixels. Closing a tile gives its space back to the other side of its split.
- **A gutter of 4 pixels** separates the two sides of a split, and shows the background. One surface still has the whole screen.
- **The reserved chord is Control and Alt** with a key, which trellis acts on and forwards to no one:
  - an arrow moves the focus to the next tile that way;
  - Shift and an arrow swap the focused tile with that one;
  - H or V chooses whether the next new surface goes beside the focused one or below it;
  - `[` and `]` narrow and widen the focused tile, moving the divider of its own split;
  - W asks the focused surface's client to close it.
  Any other key with Control and Alt goes to the focused surface, as the console's Ctrl+Alt+D does.
- **Closing is a request.** A Close event, a sixth kind, asks the client to release its surface; the tile stays until it does. The server never releases a client's surface itself: a client, the console among them, may refuse.

Amended by #705. The background is the display's setting (ADR 0051):

- **The server takes a `Settings` tree,** which the console passes at each launch. Its `background/colour`, `background/image` (QOI) and `background/placement` say what the gutters and the rest of the screen show where no surface is. With neither a colour nor an image, the server draws the weave as before.
- **The installed defaults are in `//library/display/settings`:** black, GRUB's rose, and `fill`. Init gives them to the console once it has made the library.

### 6. Persistence

- **Surfaces are ordinary memory,** so the memory server saves them with the client's other pages, and a checkpoint holds every surface as it was.
- **The framebuffer is a device page.** Its contents are not in a checkpoint, and a checkpoint leaves it writable (ADR 0005, section 4).
- **The `screen` driver is `Restorable`** (ADR 0004). When it is told that it has been restored, it maps the framebuffer again and copies its whole buffer to it. The screen is then as it was at the checkpoint, in either mode, and the holder of the screen surface does nothing.
- **Who holds the screen surface is in the checkpoint,** because the holders are persistent processes holding a persistent cap. A restore comes back in the mode it was saved in.
- **The surface caps are persistent,** so a client keeps its surface across a restore, with no work of its own.

### 7. Interfaces

The interfaces are declared in `interfaces/` (#581): the display server (create a surface, with the size it asks for), the surface (get its buffer, report damage, get its event stream, read the pointer's position, ask for a cursor shape), and the event type (key, pointer, focus, size, and, since #588, wheel). Operations that can fail are procedures that raise, not functions that return `Boolean` (idle#60).

## Consequences

- **No client can read or draw on another's surface,** and none can see a key that wasn't sent to it. This is the property that X can't give.
- **Nothing outside the `screen` driver holds the keyboard.** A program that wants keys has to be given a surface.
- **Console mode costs a copy too:** the console draws into the screen surface's buffer, and the `screen` driver copies the damage to the framebuffer. It needs the same shared mapping of a region as the display server's clients (#593).
- **A client costs one buffer** of width × height × 4 bytes. Two full-screen 1024×768 surfaces are about 6 MB.
- **Every draw is a copy.** The client draws into its buffer, and the server copies the damaged region. This is slower than drawing straight to the screen, and simple, and a screen of text is cheap.
- **A client sees only pointer events inside its own surface,** or during its own grab. It can't track the pointer across the screen, which X lets any client do.
- **The keyboard still works alone.** Every pointer action in the layout has a key chord, so the display is usable with no pointer.
- **The console moves to the screen surface** when there is a framebuffer, so text and graphics share a screen and either can be chosen without a reboot. This amends ADR 0005, which has the console on the VGA text page.
- **VGA text mode is kept** for systems that get no framebuffer from GRUB.
- **With a framebuffer, the kernel's status line is gone,** and the early messages are on the serial port until the console starts, which then shows them (#654).

## Alternatives considered

- **Choose text or graphics at boot,** with a GRUB entry for each. GRUB sets the video mode, and Rose can't change it afterwards, so the choice would be fixed for the boot. A checkpoint taken in one mode could then be restored into a boot in the other, with the clients' surfaces left with no display server.
- **The console and the display server each map the framebuffer,** and init stops one and starts the other to switch. Each would then have to be `Restorable` and redraw the screen, and each would need its own way to the keyboard and the pointer. Switching would need init, and a setting stored for it. Petal's console caps would have to be moved to a new console when the display server started.
- **Port X (Xfbdev) or Nano-X.** Both need sockets and `fork`, and X gives every client the screen and the keyboard.
- **Port Wayland.** It is closer to this design, since clients render into buffers, and it still wants sockets, `mmap` and `dmabuf`.
- **A Plan 9 style draw device** (`/dev/draw`, with rio on top). Clients send drawing commands, and the server holds the images and does the drawing and the fonts. The structure is close to this one: a server multiplexes the screen, the keyboard and the pointer, and a window sees only what it is given. It differs in where the pixels live. A draw-command server keeps every image in the server, so the checkpoint would have to save them, and it needs masks, compositing and fonts in the server. Pixel buffers in client memory come back with the client at restore, and the client can use any renderer. What this ADR takes from Plan 9 is that a window gets only its own slice of the devices, and that a window system can run inside another one (nesting, section 1). A draw-command layer for remote clients could be added later on top of the shared buffer.
- **Let clients draw straight to the framebuffer,** with the server arbitrating regions. A client would then hold a cap to the whole framebuffer, so one client could draw over the others.
- **Overlapping windows now.** They need clipping, damage tracking between windows and a stacking order. A tiled layout needs none, and floating windows can be added on the same surface interface.
- **A pointer cap for clients.** It would let every client read the pointer's position everywhere, as X does.

Amended by #586. A terminal in a new window is the same user's session:

- **The server only signals.** Control, Alt and Return is another of the server's chords. The server invokes a signal cap that it was given with `Display.Notify_Requests`, and opens nothing itself: it never calls a client, and a program starting on a new surface calls it.
- **The console opens the window.** The console on the screen launched the server and gave it the signal cap. When signalled, it creates a surface and launches `window-terminal` on it (`terminal` until #1270).
- **The window is the signed-in user's.** The console supervisor gives the console each session's caps when the session starts (`Screens.Session_Console`), with a bank below the session's for the windows, and takes them back when it ends. With nobody signed in, no window opens.
- **`window-terminal`** is the console's drawing and line editing on the window. It launches `session`, which runs the user's first program on it and waits, as the supervisor does at the console. A process can't serve a terminal and wait in a call at once, so they are two.
- **A window ends** when its program ends, or when a Close event asks it to. The terminal releases its surface and ends, and its bank goes with it, the session's among it. Signing out destroys the session's bank, which ends every window of the session; the console then releases their surfaces, since the server can't see a client end.

Amended by #1270. A session can ask for a window too:

- **The console serves a `Screens.Window_Opener`,** with one operation, `Open_Window`, which opens a window as the chord does, and fails if the console isn't on the display server or the session has 64 windows (eight before #1479). The supervisor asks for it with `Session_Console.Window_Opener` when a session starts, and gives it to petal for the `Screens.Window_Service` role. A window's petal gets it through `window-terminal` and `session`.
- **The console rescinds it when the session ends.** The opener is attached once, and every copy that a session was given fails after the rescind, wherever it went; the copies for the next session work.
- **The `terminal` command** asks for a window with it. The window program was `terminal`, and is now `window-terminal`, so that the command can have the name. In text mode petal gives the command a null cap, and it says that the console has no display server.
- **No right is needed.** The opener is the authority, and only sessions at the console have it, as only they can type the chord.

Amended by #1330. A command can draw on a surface of its own:

- **The opener opens surfaces too.** `Screens.Surface_Opener` is a `Window_Opener` with one more operation, `Open_Surface`, which returns a new surface of the display server with nothing running on it. The console serves it on the session's opener object, so one cap does both and the rescind ends both. It fails as `Open_Window` does: with nobody signed in, off the display server, or when the session has 64 windows. A surface counts as a window.
- **Petal opens the surface for the command.** A command that draws has the `Screens.Surface_Service` role, whose cap is a `Screens.Surface`. Petal asks the opener for one before it calls the command, and releases it when the call returns or fails. If the command released it already, the release fails, and petal ignores that. So a command that crashes leaves no tile behind, which it would if it held an opener of its own, since the console can't see a client end. In text mode petal gives the null cap, and the command says that the console has no display server. A command gets one surface; a command that needs more is future work.
- **No size is asked for.** The tiled layout decides it. The command reads it with `Get_Size`, and on a Size event it asks for the buffer again and redraws.
- **The console counts the windows that are still there.** A closed window's surface is released by its program, and the console isn't told. When the session's 64 slots are full, it asks each surface for its size and forgets those that fail, before it refuses.
- **Close asks the command to end.** It returns, and petal releases the surface. A command that ignores Close keeps its tile until it ends or the session does.
- **The shell waits** while a graphical command runs, as it does for any command. A script that opens one and goes on, such as the display's start script (#1327), runs it in the background (#142).

Amended by #1479. Once the process tables grow (#1440), there can be more windows:

- **Trellis serves at most 64 surfaces,** on all nine workspaces and the toolbar together, and **a session has at most 64 windows.** Both were eight. Trellis counts the console's own surface and the toolbar's, so it refuses a surface before the session's slots are full.
- **A window that isn't shown keeps its buffer,** so the windows on hidden workspaces cost memory as the shown ones do: about 3 MB for each at 1024×768. When memory is short they are paged out, as any memory is.
- **Trellis's handover state (format 7) holds only the windows that are used,** each with its index, and the workspaces' lists with their lengths, so a later limit needs no new format. Trellis still takes over from formats 1 to 6, which hold eight windows.

## Open questions

- **A framebuffer that was there and now isn't.** A checkpoint saved with a `screen` driver running, restored on a boot where GRUB gave no framebuffer. Future work.
- **How the mode is changed.** The command that asks the console to switch, and where the console gets the cap that starts the display server (#655).
- **The pixel format** if the mode GRUB gives isn't 32-bit. The `screen` driver could convert, or treat the mode as no framebuffer.
- **Who starts what runs in a window.** The server creates a window on request, for example from the key chord for a new window, and the request has to name or reach whatever receives the surface and manages it. The server might hold a cap to a launcher for this, or the request might carry one. Which, and where that cap comes from, is not decided here. Answered by #586, below.
- **The cursor.** A software cursor needs the pixels under it saved and restored, or redrawn with each composed frame. Which is simpler depends on how the server composes.
- **Other pointers.** USB mice and touch need a USB stack, which Rose doesn't have. The pointer interface should not assume PS/2.
- **Vsync and tearing.** Copying while the display scans out can tear, and nothing in Rose gives a vertical blank.
- **How a surface's buffer is resized** while the client may still be drawing into the old one.
