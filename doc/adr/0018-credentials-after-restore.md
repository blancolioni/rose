# 18. Credentials after a restore

- **Status:** Accepted
- **Date:** 2026-10-30
- **Amended by:** #1355, at its acceptance: a persistent lock process runs the lock prompt, and with a display server the whole display locks (section 2)
- **Related:** [ADR 0001](0001-capability-revocation.md) (revocation), [ADR 0003](0003-directories-files-and-users.md) (users), [ADR 0004](0004-restore-notification.md) (restore notification), [ADR 0005](0005-persistent-console.md) (persistent console), [ADR 0015](0015-process-ownership.md) (sessions), [ADR 0022](0022-display-server.md) (the display server), #453 (login), #455 (auth), #457 (login command), #507 (console lock), #508 (suspending a login's caps), #512 and #526 (the supervisor)

## Context

Restore brings back every persistent process with the caps it held. That is the point of it, but a login is state that restore shouldn't bring back as it was.

Today, `login` asks for a name and password, calls `Auth.Login`, and launches petal with the `User` interface it got. `login` then blocks in its call to petal until petal logs out. If Rose is restored while petal is running:

- **The session is back, and nobody has authenticated.** Whoever is at the keyboard is that user. The restore may follow a power cycle, or hours after the user left, and it may be a different person.
- **The console shows what the user was doing.** The screen is lost at a restore, but vga-console keeps a copy in its persistent memory and redraws it (ADR 0005).
- **Nothing is told to ask again.** `Restorable` (ADR 0004) is delivered when a process next receives. `login` is blocked in a call, which ADR 0004 says a restore doesn't make safe, so it hears about the restore only when petal exits.
- **It isn't only the console.** Any process that holds the user's caps, such as a background job, still has them. ADR 0003 says it plainly: holding a user's cap is being that user.

This is a case of something more general. A restore stretches time and can change who is present, so authority that was granted on the strength of an authentication needs to be confirmed again.

## Decision

### 1. A restore ends the authentication, not the session

After a restore, nobody is authenticated until they authenticate again. The session itself is kept: its processes, their memory and their caps are as the checkpoint left them. A user who unlocks the session finds their jobs still running.

### 2. The screen locks, and a lock process asks for the password again

**The console and the display lock themselves.** Both consoles (vga-console and surface-console) are `Restorable`, and the display server, trellis, becomes `Restorable` too. The kernel delivers `Restored` before anything else they receive (ADR 0004). On `Restored` each one locks, before it handles any input:

- **The console shows a lock screen.** It doesn't redraw the screen it saved, and it doesn't deliver input to the session's reads. It already empties its input at a restore (#523).
- **trellis locks the whole display.** It hides every surface, the session's windows among them, shows only the console's surface, and sends keys only to it. A system without a display server has only the console to lock.
- **The lock is part of their saved state.** A checkpoint taken while locked restores locked, and a restore always locks, whatever the checkpoint held.
- **Only the lock process unlocks them,** with a cap that nothing else holds.

**A lock process runs the prompt.** The supervisor (#512, #526) can't: it waits for the session in a call to petal, and a process blocked in a call hears of a restore only when the call returns (ADR 0004). A new persistent process, `lock`, is `Restorable` and is never in a long call, so it hears `Restored` at once.

- **The supervisor tells it about sessions.** At the start of a session the supervisor gives `lock` the session's user, and at the end it tells `lock` that the session is over. These are short calls, and `lock` answers them at once.
- **On `Restored` during a session,** `lock` launches `login` in lock mode for the session's user. `login` asks only for the password and checks it with `Auth.Login` for that user, so only their password unlocks. On success, `lock` unlocks the console and trellis. The console redraws its saved screen, trellis shows the surfaces again, and input goes to the session. The supervisor never knew: it is still waiting for petal.
- **On `Restored` with no session,** `lock` unlocks at once. The supervisor's call to the transient `login` fails, as it does now (#526), and it launches `login` again.
- **The prompt reads through the lock.** The console holds the session's reads while it is locked, and `lock` gives `login` a terminal of the console's that is served only while locked.

`login` stays transient in lock mode, so the password it reads never reaches a checkpoint. A restore while the lock prompt is asking ends that `login` too, and `lock` launches it again, still locked. Neither the console nor trellis checks passwords. `auth` is where credentials are, and `lock` holds the `Auth` that its `login` is given.

### 3. A login's caps are held so that `auth` can suspend them

The console lock stops the person at the keyboard. Authority that a login gave to other processes is stopped in a way that doesn't depend on them cooperating, because an untrusted process can't be relied on to give up its caps.

- **A derived cap per login.** `Auth.Login` returns a `User` cap derived (ADR 0001, layer 1) from the user server's, and what a session holds comes from that. Each login is one subtree of the derivation tree.
- **Suspension.** ADR 0001's derivation records gain a flag. A cap that is suspended, and every cap derived from it, fails with an error of its own. It isn't `Invalid_Capability`, so a holder can tell that it must authenticate again, and it isn't permanent, as rescind is.
- **`auth` is `Restorable`.** On `Restored` it suspends every login's subtree, before it handles any other request.
- **Resume.** When the user has authenticated again, as in 2, `auth` resumes the subtree. Holders keep their caps and carry on, without having to be given new ones.
- **The same mechanism covers more.** An idle timeout, suspending one user, and the caps of network connections later are suspensions that `auth` makes for another reason (#508).

### 4. Console and caps are separate

The lock stops input and hides the screen. Suspension stops the authority that processes hold. Either is useful alone: a console with no suspension still locks out the person at the keyboard, and suspension still stops a background job when the machine isn't at a console. The decision needs both.

## Consequences

- **The session survives a restore.** A user who unlocks it finds their jobs, as a screen lock does. A restore stays an ordinary event and doesn't cost anyone their work.
- **Jobs keep running while the console is locked,** until they use a suspended cap. A job that holds only caps that aren't from the login, such as a computation, is not stopped.
- **`login` gains a lock mode,** which asks for one user's password and nothing else.
- **One more persistent process, `lock`,** which holds an `Auth`, launches `login` and can unlock the screen. The supervisor gains a call to it at the start and end of each session.
- **trellis and the consoles gain a lock,** which only `lock` can open, and trellis becomes `Restorable`.
- **The kernel gains suspension.** A flag on derivation records, checked on every invocation of a derived cap and saved in the checkpoint. It depends on the derive operation (#115).
- **Caps outside the chain are not suspended.** The console, `Find_Command` and similar caps don't come from the login, which is right. Caps that a process obtains by calling a suspended cap are in the chain only if they are derived from it.
- **Memory and hardware caps can't be suspended this way** (ADR 0001, layers 2 and 3). A process with a mapped page keeps it.
- **A disk that is stolen isn't protected.** A checkpoint holds the screen, memory and caps of the session, unencrypted. This decision is about a restore, not about data at rest.

## Alternatives considered

- **End the session at a restore.** Destroying the session's bank (ADR 0014 and ADR 0015) would end petal and all its jobs, and show the login prompt. It is the simplest and the strictest, and it is unacceptable: a restore happens after every reboot, and every restore would end every user's work.
- **Each process drops its credentials on `Restored`.** It would need every process to cooperate. A process that doesn't is the one the user needs protection from.
- **Rescind the login's caps, and issue new ones after authentication.** It works with what ADR 0001 has, but the holders have to be given the new caps, and petal holds the old `User` as an argument it can't replace. Suspension keeps the caps.
- **Lock only petal, not the console.** Petal is the user's own process and can't be relied on to hide what the console redraws or to refuse input.
- **`login` registers a prompt with the console when it starts a session.** This was the decision as first proposed, when `login` launched petal and waited for it. Since #526 `login` is transient and hands the user to the supervisor, so nothing of it is left to register.
- **The supervisor runs the prompt,** as #512 planned. It would wait for petal in an open call (#1068), so that a restore notice reaches it during a session. That keeps the session's state in one process, but it needs kernel work that belongs with tasking (ADR 0043, 0.6.0). Once open calls exist, `lock` may be folded into the supervisor.
- **The console runs the prompt.** It hears `Restored` at once, but it would need `Auth` and a way to launch `login`, and credentials stay out of the console.
- **Lock only the console under a display server.** The session's windows would stay on the screen and take keys.
- **Decide by how long the machine was down.** A restore doesn't know how much time has passed, or whether the person at the keyboard changed.

## Open questions

- **Who may unlock.** Only the session's user, or also an administrator, and how an administrator would be known.
- **Failed attempts.** `login` waits after a wrong password. The lock needs the same, and perhaps a limit.
- **Output while locked.** What background jobs write to the console while it is locked: hold it in the console's buffer, or drop it.
- **Suspension in the kernel.** Whether it is a new kernel operation, or can be done with rescind and reissue at the cost of replacing caps, as in the alternatives.
- **Caps already passed on.** A server that was sent a cap before it was suspended keeps what it did with it. A suspension doesn't reach into a server's own state.
- **More than one console.** Each would lock for its own session.
- **How the unlock reaches trellis.** The console launches trellis (#655), so the console may pass the unlock on, or `lock` may be given a cap of trellis's own.
- **Who starts `lock`, and how the supervisor gets its cap.** Init wires the supervisor at install; `lock` would be wired alongside it.
- **The login prompt after a restore.** The console is locked until `lock` sees there is no session, and the supervisor's new `login` may write to it before then.
- **Drawing while locked.** Windows that draw to a hidden surface: trellis keeps the drawing, or the surface's owner draws again after the unlock.

## Follow-up work

- Console: lock on restore, and unlock by authenticating again (#507).
- Credentials after a restore: suspend a login's caps until the user authenticates again (#508).
- Tracker: 0.5.0, login after a restore (#1355).
