# 55. Pipes: running a pipeline from a shell that waits for one call

- **Status:** Accepted
- **Date:** 2026-12-02
- **Amended by:** #1969, where the runners and the text adapters are tasks in petal (sections 2 and 3); #2054, where petal serves the pipes (section 1)
- **Related:** #341 (this decision), #1343 (views in a pipeline), #1066 (several processes in one kernel process), #1216 (typed roles), #1217 (the text adapter), [ADR 0002](0002-typed-commands-and-directory-caps.md) (typed commands), [ADR 0006](0006-signals.md) (signals), [ADR 0010](0010-resources.md) (resources), [ADR 0011](0011-end-of-file-at-the-console.md) (end of file), [ADR 0013](0013-typed-streams.md) (typed streams), [ADR 0015](0015-process-ownership.md) (process ownership), [ADR 0026](0026-commands-commit-their-own-versions.md) (commands commit their own versions), [ADR 0049](0049-text-renderings.md) (text renderings)

## Context

`first | second` runs both commands at once, with `first`'s standard output as `second`'s standard input. ADR 0013 (section 5) says what the shell puts between two commands' streams, and petal already decides it, in `Petal.Stream_Types`. What's missing is a way to run the commands.

Petal runs a command by calling its command endpoint and waiting for the reply, which comes when the command ends (ADR 0002). The reply is the command's result, and petal needs nothing else to know it's done. But a process can wait for only one reply at a time: a call blocks the caller until it's answered, and ADR 0006 allows a process one paused call, with signals handled while it waits. So petal can't call two commands and then wait for both.

`render`, the text adapter (#1217), already ran beside a command. It could, because it was a server: its call returned at once with a writer, and it carried on serving until the writer was released. (Since #1969 the adapter is a task in petal, which serves the writer itself.) Ordinary commands don't work that way. Their call is their whole run.

Rose has no pipe either. A stream between two processes needs something to hold what one has written until the other reads it, and to make each wait for the other.

## Decision

### 1. A pipe is a process

`pipe` is a server command, as `render` was:

```
command Rose.Core.Pipe : Caps.Create_Endpoint is
   Input  : out Streams.Releasable_Writer;
   Output : out Streams.Releasable_Reader;
end Rose.Core.Pipe;
```

- **It holds a bounded buffer.** A `Read` from an empty pipe waits until something is written, and a `Write` to a full one waits until there is room. The waiting call is deferred (#1072), so the pipe goes on serving the other side.
- **Releasing `Input` ends the stream** (ADR 0010). Once the reader has had everything, each `Read` returns nothing, which is end of file (ADR 0011). Unlike the console's end of file, it stays: every later `Read` returns nothing too.
- **Releasing `Output` closes the pipe.** A waiting `Write` fails with `Closed`, and every later one fails, since the writer is gone, so a producer whose consumer has stopped reading stops too, and doesn't wait for ever.
- **Petal launches each pipe in a sub-bank of its own,** and destroys the bank when the pipeline ends. Anything left in it goes with the bank.

Amended by #2054: petal serves its pipelines' pipes itself, with the same buffer and the same behaviour (`Rose.Pipe_Buffers`, which `pipe` uses too), so a pipe costs no process. Petal's server task answers both ends, and never waits: a read or a write that can't go on is deferred. Commands use a pipe through its caps, but petal's own tasks, its runners and adapters, don't: a call to one of petal's own endpoints is never taken, so they write to a pipe and end its input by calls in petal. A pipe lasts as long as its line, or its background job, and petal has 16. The `pipe` command stays, for a program that wants a pipe of its own, such as the self tests.

### 2. A runner holds each call that petal can't

Amended by #1969. The runner is a task in petal (`Petal.Runners`), now that a process can have several calls open at once (ADR 0043, section 3). Until then it was `stage`, a small server command whose first call returned at once, and whose last, `Wait`, returned the result.

Petal gives a runner the command's endpoint, and the launch call exactly as petal would make it (words, caps and a copy of the argument buffer). Petal also gives it the writers to release when the command ends: its pipe's `Input`, or an adapter's writer if there is one. (Amended by #1969: the runner finishes an adapter in petal, which renders what is left and then releases the pipe's `Input`.)

- **Petal goes on once the runner has made the call.** The runner makes the command's call as an open call, and waits for it in petal's place.
- **When the command ends,** the runner releases the writers it was given, in order, which ends the next stage's input, and keeps the command's result.
- **Petal waits for the result,** once there is one, after the stages to its right have ended.
- **Petal calls the last stage itself,** as it calls any command, so a pipeline of n commands has n − 1 runners. A command with no pipe has none, and runs as it does now.
- **Petal has at most 16 runners,** for the stages and the jobs that are running (ADR 0002, section 8). Each holds an open call for as long as its command runs, and a process has 24 (`Rose.Limits.Max_Open_Calls`), which leaves room for petal's own. A line that needs another runner fails with `too many stages and jobs running`.
- **Commands don't change.** A command in a pipeline is launched and called exactly as at the prompt. Only its stream caps differ.

### 3. How petal runs a pipeline

1. **Parse.** An unquoted `|` separates the stages, with or without spaces around it. Each stage is a command line as now, with `sudo` if it needs it. `cd` and `pwd` can't be stages. `>` and `>>` belong to the last stage only.
2. **Bind every stage** before anything starts: its arguments, its roles and its streams. For each pair, `Petal.Stream_Types.Connect` decides (ADR 0013, section 5):
   - `Direct`: a pipe between them.
   - `Text_Adapter`: a pipe, with petal's adapter writing the canonical form into it (#1969; until then `render --canonical`), so the consumer reads one JSON object to a line (ADR 0049).
   - `Refused`, or a view that can't be found: an error at the prompt. Nothing has started.
   - A generic command's `T` is the record of the stage before it (idle#142). A bounded one's view is #1343.
3. **Start the pipes, the adapters and the runners,** from left to right. A failure here destroys what was started, and reports the stage.
4. **Call the last stage.** Its output is the console, petal's adapter, or the redirected file, as for any command.
5. **When it ends, release its input pipe's `Output`,** and `Wait` on the runner to its left. Repeat, right to left, until every stage has ended.

### 4. Results

- **Each stage's failure is reported** with its command's name, in the order the stages are, as for a single command.
- **A failure caused by a closed pipe isn't reported.** A producer whose consumer ended first fails a `Write` with `Closed`, and that means only that the rest of its output wasn't wanted. Petal knows the pipe was closed, because it closed it.
- **A redirection is committed only if every stage completed** (ADR 0026). `a | b > f` leaves `f` as it was if `a` failed, even if `b` didn't.

## Consequences

- **Pipelines work with every command,** text and typed, with no change to commands or to idle.
- **A pipeline costs a process for each stage:** a pipeline of n commands uses n. The runners and the adapters were processes until #1969, when a records-to-text join also cost a `render`, up to 3n − 2 in all, and the pipes were until #2054, which left 2n − 1. Petal has 4 adapters, for the joins and a table at the console, and 16 pipes. The process limit is 80, so pipelines are a few stages long until #1066.
- **Each write through a pipe is copied twice,** into the pipe and out of it.
- **The first stage reads the console,** so `cat | sort` works interactively, and Ctrl-D ends `cat`'s input as usual (ADR 0011).
- **A stage that never ends,** whose consumer never stops reading, holds the prompt, as a single command does. Ending a job from the console is separate work.

## Alternatives considered

- **One stage after another,** each writing all of its output into an unbounded buffer before the next starts, as MS-DOS did. It needs no runner and no waiting, but a producer that never ends, or one that reads the console, would never let the next stage start.
- **Commands that reply at once** and report their end through a separate cap. Every command's generated main would change (ADR 0002), and the call would no longer be the command's run.
- **Several waiting calls in petal,** with call numbers in the reply caps. This is the kernel change that #1066 plans for user-mode processes. It's the right end state, and the runner is built to be removed when it comes. (Open calls, ADR 0043, made it a task in petal instead, #1969.)
- **The pipe makes the producer's call.** The pipe would be waiting for the call while the producer waits for the pipe to take its writes.
- **Unbounded pipes.** A fast producer and a slow consumer would fill the heap. A bounded pipe makes the producer wait, which is what the consumer needs.

## Implementation

1. `pipe`: the server, its install-list entry, and a self test of a full pipe, an empty one, end of stream and a closed reader.
2. `stage`, and petal's parsing, binding and running of a pipeline, with `Direct` joins. `test-boot` checks `cat //system/version | cat` and `list | sort Name`.
3. `Text_Adapter` joins with `render --canonical`, and the refusal of text into records. `test-boot` checks `list | cat`.
4. The Rose Book: pipelines, in the chapter on petal.
