# 63. Interpreters: programs that take lines, served to any front end

- **Status:** Accepted
- **Date:** 2026-12-12
- **Related:** #1554 (the terminal front end, which this decision rescoped), #1556 (cursor keys), #1557 (history), #791 (petal serves the interface), #1575 (script front end), #1576 (sessions), #1577 (`scheme`), #1578 (`leander`), #1579 (Ctrl-C), #1076 (`Interrupt`), #1037 (the `scheme` command), #1486 (the `leander` command), #1555 (replacing a running REPL), #525 (`User.First_Process`), #526 (the console supervisor), #142 (background jobs), #1347 (call size), #1720 (toolbar buttons, which amended it with section 8), #1716 (the display start script's buttons), #1715 (`sign-out`), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0006](0006-signals.md) (signals), [ADR 0011](0011-end-of-file-at-the-console.md) (end of file at the console), [ADR 0031](0031-updating-an-installation.md) (updating an installation), [ADR 0032](0032-replacing-a-running-process.md) (replacing a running process), [ADR 0059](0059-scripted-layouts.md) (trellis's scripts, run by Raven)

## Context

Several Rose programs read a line, act on it, and print something: petal, the `scheme` REPL (#1037), the `leander` REPL (#1486), and later a debugger. Each one reads its own lines from the console, and #1554 planned to give them a shared library for it: the program reads keys with `Read_Key`, edits the line, and calls back into itself for completions.

That keeps the person at the keyboard and the language in the same process, and the same loop: the program reads, so the program decides how lines are read.

### What exists today

- **Petal reads lines with `Ada.Text_IO`** (`Petal.Read`), and the console's line discipline edits them (#397). Petal sees nothing until Return, so it can't complete a word on Tab (#791).
- **A REPL is blocked as a client** while it waits for a line: in the console's `Read`, or in `Read_Key` with #1554. ADR 0032 replaces only a process that is blocked receiving, between calls, so a REPL can't be replaced while it waits for the user. That is why #1555 needs an ADR of its own.
- **Petal is launched by whoever starts the session:** the console supervisor at the console (#526), and `session` in a terminal window (#586). Both launch the user's first program, from `User.First_Process` (#525), with the console, and wait for its launch call to complete.
- **Petal gives the console to a command that takes the `Screens.Console` role,** such as `kilo`, and turns line editing, echo and attributes back on when it ends.
- **Only a terminal can be typed at.** A script, a test or another program can't drive petal or a REPL except by pretending to be a keyboard: `test-boot` and `test-scheme` type into QEMU with `qemu-keys.py`, or pipe a file into `scheme -q`.
- **Ctrl-C gives ETX** (ADR 0011). ADR 0006 section 4 plans `Interrupt`, which the line discipline would send, but it isn't implemented yet, and neither are pausable calls (section 5).

## Decision

### 1. An interpreter is a server that takes lines

A program that takes lines serves `Commands.Interpreter`, and never reads the console itself. What it is asked:

```
interface Commands.Interpreter is
   type Execute_Result is (Done, More, Failed, Interrupted, Finished);

   function Execute
     (Line   : String;
      Output : interface Streams.Writer)
      return Execute_Result;
   --  Run one line, and write what it prints to Output. Done, More (the
   --  line is part of a form that isn't finished yet), Failed,
   --  Interrupted, or Finished (the interpreter's session is over, for
   --  example after `logout`).

   function Complete
     (Line   : String;
      Cursor : Natural)
      return Natural;
   --  The number of words that could replace the word before Cursor in
   --  Line. The interpreter keeps them until the next call of Complete.

   function Completion_Start return Natural;
   --  Where the word that the candidates replace starts in Line.

   function Candidate (Index : Positive) return String;
   function Candidate_Suffix (Index : Positive) return String;
   --  A candidate, and the text that goes after it when it is the only
   --  match: a space, a '/', or nothing.

   function Prompt return String;
   --  What to show before the next line: a continuation prompt after
   --  Execute returned More.

   procedure Discard;
   --  Forget a form that isn't finished, as when Ctrl-C is typed at a
   --  continuation prompt.

   procedure End_Of_Input;
   --  The user ended the input at the prompt (ADR 0011). The
   --  interpreter's next Execute returns Finished, or it carries on, as
   --  it chooses.
end Commands.Interpreter;
```

What matters:

- **`Execute` takes only somewhere to write.** It runs the line and collects nothing itself: the caller decides where the output goes. The terminal front end gives the console's writer; a test, a script runner or an application gives a writer of its own that keeps the text. An interpreter never needs to know which.
- **Output goes to the writer as it is written.** `Execute` doesn't collect the output and return it: a long output would wait for the end, and a call carries at most 4096 bytes (#1347).
- **The terminal isn't passed in.** An interpreter that needs one for its own purposes, as petal does for a command such as `kilo`, gets it when it is launched (section 4). The front end and the interpreter take turns with it: the front end doesn't read it while `Execute` runs (section 2).
- **Completion is asked for in several small calls,** `Complete` and then `Candidate` for each one, as `Common.Tree` gives its entries, rather than as a stream of candidates that the interpreter would have to serve.
- **Completion is a question, not a callback.** The interpreter knows its language: petal's commands, files and `[root]` names (#791), Scheme's bound symbols. It doesn't know how the candidates are shown.
- **A form that spans lines is the interpreter's business.** It keeps the unfinished text, returns `More`, and gives a continuation prompt. The front end needs no idea of brackets or quotes.

### 2. A front end does the reading

A **front end** holds an interpreter and a way to reach a person or a script, and calls `Execute` with each line.

- **The terminal front end** reads keys with `Read_Key`, edits the line, keeps the history, completes on Tab by asking `Complete`, and shows the candidates. This is what #1554 planned as a library, with #1556 (cursor keys) and #1557 (history) on top of it. There is one of it, and it works with every interpreter.
- **The history belongs to the front end,** one for each interpreter it holds. It is in the front end's memory, so it is kept across a restore with the rest of the process.
- **Other front ends are small:** a script runner that sends each line of a file; a test that sends lines and compares what comes back, instead of typing into QEMU; a window in an application that gives its user a Scheme console. None of them needs to edit a line.
- **While `Execute` runs, the front end doesn't read the console.** The interpreter, or the command it runs, has it. When `Execute` returns, the front end sets the terminal back as it needs it, as petal does after a command now.

### 3. Sessions start a front end and an interpreter

- **`User.First_Process` names the interpreter** (#525): petal by default, and possibly `scheme` for a user who wants that.
- **The launcher starts the interpreter, then the front end with it.** The console supervisor and `session` launch the interpreter as a server, in the session's bank, and then the terminal front end, with the interpreter and the console. They wait in the front end's launch call, as they wait in petal's now.
- **The session ends when the front end's launch completes,** which it does when `Execute` returns `Finished`. Ending the session's bank ends the interpreter with it.
- **This changes petal's contract with the supervisor,** which #526 kept unchanged: the supervisor waits for the front end, not for petal.

### 4. Petal is an interpreter

- **`Execute` runs one line,** as petal's loop body does now: parse, bind, launch, wait, report.
- **Output goes to the writer given to `Execute`:** petal binds it as the command's `Standard_Output`, in place of the console's writer.
- **A command with the `Screens.Console` role gets petal's own console,** the one petal was launched with, as now. Petal launched without one, by a script or an application, refuses such a command, as it refuses one that needs the console in the background (#142).
- **A command that reads standard input reads petal's own `Standard_Input`,** as now.
- **Petal resets the terminal after a command that had it,** as it does now.
- **The startup file is still petal's own.** Petal runs `.petalrc` when it starts, before it serves `Execute`, as it does now, and a non-interactive petal (#1327) needs no front end at all.
- **Background jobs are unchanged** (#142). Petal collects ended jobs before it answers `Prompt`, as it does before showing a prompt now.

### 5. Ctrl-C interrupts the interpreter

- **The launcher gives the front end the interpreter's `Interrupt` signal cap,** which it can make because it holds the interpreter's process cap (ADR 0006, section 6). The interface doesn't give one out: who may interrupt an interpreter is decided by who started it.
- **Ctrl-C during `Execute` sends `Interrupt`.** An interpreter handles it (ADR 0006, section 4), so it isn't ended. Petal is blocked in the job's launch call, which is cancelled with `Interrupted`; it ends the job's bank, and `Execute` returns `Interrupted`.
- **Ctrl-C at a prompt** throws away the line being typed, and calls `Discard` if the last `Execute` returned `More`. Nothing is sent.
- **An interpreter that computes without calling anything** doesn't see `Interrupted` until its next call (ADR 0006, section 4). Raven's evaluator, in a loop, never calls. Until the run-time system can break into running code, such an interpreter needs a limit of its own, as `scheme`'s step limit is.
- **Until `Interrupt` is implemented,** Ctrl-C during `Execute` does what it does now.
- **Amended by #1579: as built.** One rule: whoever runs a line sets the console's interrupt (`Screens.Terminal.Set_Interrupt`) while it runs, and clears it afterwards. When they nest, the inner one set it last, so it wins.
  - **Petal** sets a foreground command's `Interrupt` around the command's call (ADR 0006, as amended by #1076). For a command that completes with an interpreter, such as `scheme`, that call is short, and petal then gives `prompt` the command's `Interrupt` with the interpreter. For `prompt --interpreter NAME`, it gives `prompt` the `Interrupt` of the `NAME` it launches: idle's `With_Interrupt` aspect on `prompt`'s `Interpreter` argument adds an optional cap after it, which the metadata names, so that petal knows to fill it.
  - **Prompt** sets that cap around each `Execute`, and none while a line is typed. So Ctrl-C during a line goes to the interpreter, and Ctrl-C while a line is typed is a key that throws the line away. Prompt also ignores `Interrupt` (#1663), for when petal runs it as the foreground command.
  - **Ctrl-C never goes to petal itself.** The session gives `prompt` no cap for petal. Petal's own work between commands is short, and handling `Interrupt` there would mean catching `Interrupted` at every call. This replaces "petal handles it and ends the job's bank" in the second point above: petal has no bank for each job.
  - **Scheme handles `Interrupt`.** A call it is waiting in, normally a write to the console, fails with `Interrupted`, and Raven asks the kernel with `Take_Interrupt` (#1664) every 4,096 instructions, so a loop that makes no calls stops too. `Execute` returns `Interrupted`: the form stops, the rest of the line is dropped, and what was defined before stays. The step limit stays, for a form that runs while no one is at the console.

### 6. Interpreters can be replaced

- **An interpreter waits for the next line blocked receiving,** between calls. That is the state ADR 0032 replaces a process in, so an interpreter that implements `Replaceable` can be replaced like any other persistent process. A REPL's definitions go across in its state stream. #1555 needs no ADR of its own.
- **The front end is still a client while it waits for a key.** It has little state: the history and the line being typed. Replacing it is a question for the front end alone, and doesn't touch any interpreter.

### 7. Embedding is still allowed

ADR 0059 links Raven into trellis, and trellis calls it directly. That stays as it is. `Commands.Interpreter` is for a program that a person, a script or another program talks to in lines, not a requirement on every program that runs a language.

### 8. A command can send lines to petal

Added by #1720, for toolbar buttons (ADR 0058).

- **A role gives a command the interpreter of the petal that runs it.** `Commands.Interpreter_Service` gives it as `Screens.Surface_Service` gives a surface. The first command with it is `button`, which sends its line when it is clicked.
- **The cap is for a second object of petal's interpreter, which runs only lines in the background.** A line that doesn't end with `&` or `&NAME` fails, and petal writes why to the caller's writer. The front end's object is unchanged. So a command can't run a line that reads the console beside the front end, or one that petal would wait for while the front end waits for petal. The limit comes with the cap that the command holds, not from a check in the command.
- **A command's `logout` signs out.** The front end waits for a key, and nothing can tell it that its session is over. So `logout`, and `sign-out`, from a command end the session signed in at the console, as `sign-out` does (#1715). The second object ignores `End_Of_Input`.
- **A command with the role runs only in the background.** In the foreground, petal would wait in the command's launch call, and wouldn't answer its lines. Petal refuses it with a message.
- **The second caller waits** (see Open questions). While petal runs a line, from its front end or from a command, it receives only job ends, so the other's call waits until petal is free.
- **Petal that isn't interactive serves it as well.** The petal that runs a display start script (#1327) makes its interpreter when a job is given it. It then answers lines and job ends until its last job ends, and ends as before (#1716). It has no front end, so only `Execute` matters to it.
- **The writer is the command's own `Output` argument,** as `script`'s is (#1632). Petal gives it the console's writer, or the file's, and a pipe's can't be passed on yet.

## Consequences

- **One line editor, for every interpreter.** Cursor keys, history and search are written once, in the terminal front end, and petal, `scheme` and `leander` all get them.
- **Interpreters are simpler.** They don't read the console, edit lines or show completions. They answer `Execute`, `Complete` and `Prompt`.
- **Tests can drive an interpreter directly,** with lines and expected output, instead of typing through QEMU. A REPL's own tests can run from a script front end.
- **Any interpreter can run in a terminal window,** and a window can be opened on `scheme` as easily as on petal.
- **A REPL can be replaced in an update** (section 6), which takes #1555 out of the way.
- **Ctrl-C depends on `Interrupt`** (ADR 0006, section 4), which isn't implemented yet. Until it is, a running line can't be stopped from the keyboard, as now.
- **Each session has one more process,** the front end, and each line costs a call to the interpreter, and each Tab a call to `Complete`. Both are small next to the work of running a command.
- **Petal's launch changes.** The supervisor and `session` launch petal as a server and wait for the front end. Petal's command IDL gains the `Commands.Interpreter` it serves.
- **A command that reads standard input** still reads the interpreter's own standard input, the console when a session started it. Typed-ahead input (ADR 0011) goes to the front end while no `Execute` is running, and to the interpreter's command while one is.

## Alternatives considered

- **A line-editing library in every program,** as #1554 planned. Every interpreter links the editor, history and completion display, and stays a client blocked in `Read_Key`, so it can't be replaced. Only a terminal can drive it.
- **Completion in the console's line discipline,** with the console calling back into the program on Tab. The console would need a cap to every program that reads from it, and would call its own clients.
- **The interpreter calls the front end** to read a line, passing a completion cap. The front end is shared, but the interpreter is still a client blocked waiting for the user, and the front end has to call back into it for completions while the interpreter's call is open.
- **`Execute` returns the output.** Simple for a caller that wants the text, but output would arrive only at the end, and is limited by the size of a call. A caller that wants the text gives a writer that collects it.
- **The console passed to `Execute`,** as a `Stream` or a `Terminal`, so that petal could give a terminal to a command such as `kilo`. Every interpreter would have to take a terminal it doesn't use, and an operation can't accept descendants as a command argument can (ADR 0012, section 6). Petal already has the console from its launch.
- **A pseudo-terminal,** as Unix does: the front end owns a terminal and the program reads it. Rose has no pseudo-terminals, and a byte stream carries no prompt, no completion and no "this form isn't finished", which the front end would have to guess from the bytes.
- **A separate `Is_Complete` operation** for forms that span lines. The front end would ask before every `Execute`, and the interpreter would parse each form twice.

## Open questions

- **Typed results.** `Execute` writes text. A typed result, bound to a variable in the front end or a script, is left to the typed shell work.
- **Several front ends on one interpreter,** for example a terminal and a test on the same `scheme`. One `Execute` at a time is enough for now; the second caller waits. A command with `Commands.Interpreter_Service` is such a second caller of petal (section 8).
- **The front end's name,** and whether it is one program with a terminal, a script and a test mode, or one each.
- **Breaking into running code,** for an interpreter that computes without calling anything (ADR 0006, section 4).

## Implementation

1. `Commands.Interpreter` in `interfaces/`, with the terminal front end (#1554).
2. The terminal front end, with line editing, Ctrl-C at the prompt, Ctrl-D and completion (#1554), then cursor keys (#1556) and history (#1557).
3. A script front end, and a test of an interpreter through it (#1575).
4. Petal serves `Commands.Interpreter`, with completion (#791).
5. The console supervisor and `session` launch the interpreter and the front end (#1576).
6. `scheme` serves `Commands.Interpreter` (#1577), then `leander` (#1578, after #1486).
7. Ctrl-C during `Execute` (#1579), when `Interrupt` is implemented (ADR 0006, section 4; #1076).
8. The Rose Book: the Petal chapter, where it says how petal reads lines and how a session starts.
9. `Commands.Interpreter_Service`, petal's second object, the start script's petal serving it, and `button` (#1720).
