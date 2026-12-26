# 2. Typed commands, directory capabilities and typed streams

- **Status:** Accepted
- **Date:** 2026-10-23
- **Related:** [ADR 0001](0001-capability-revocation.md) (capability revocation), #118 (membrane library), #119 (petal runs commands inside a membrane), Petal Shell project
- **Amended by:** [ADR 0012](0012-argument-modes-writable-interfaces-and-transactions.md), where the mode is the direction, the interface type is the right, and the command is the transaction (sections 1, 4 and 5); [ADR 0044](0044-petal-paths-as-uri-references.md), where a path names a directory in the table as `//name/path`, and a relative path starts from the current directory (section 5); #142, background jobs (section 8); #2228, a user binds a role with petal's `with` (section 1)

## Context

Rose is a persistent capability system. A process can only act through the capabilities it holds, and there is no global file namespace. This ADR sets out how the shell, commands and inter-process data should work with that model, rather than copying the Unix model of argv strings, a working directory and byte pipes.

### What exists today

- **Petal formal arguments.** Built-in commands declare formals that are named (long and short names) or positional, with defaults (`Petal.Formal_Arguments`). The argument types are Boolean, Integer, String, read stream and write stream.
- **External commands don't run yet.** Petal's `Execute` prints `launching:` with the command's launch cap and returns. External programs have no way to declare their own formals.
- **Launch is untyped.** `Launch.Launch` takes a `Capability_Array` and an `Environment` storage array. The caller and the program agree on what they mean by convention only.
- **Standard streams travel by position.** The launcher builds a `Cap_Set` whose first three entries are standard input, output and error, followed by system caps such as create-endpoint. The launched process finds that set in slot 2 of its cap table, and its run-time system reads the streams from entries 1 to 3. The layout is documented only by comments in `init`.
- **Directory and file interfaces.** `Directory` offers lookup (`Find_Entry`, `Get_Ordinary_File`, `Get_Directory`, `Read_File`) and creation (`Create_File`, `Create_Directory`) on the same interface. `File` is `Stream` plus `Seekable`, and `Stream` is `Stream_Reader` plus `Stream_Writer`, which carry raw storage arrays.
- **The IDL compiler.** `src/tools/idl` compiles `interfaces/*.idl` into Ada client and server packages in `src/library/kernelapi/generated`. It is built with alix, the package manager that predates Alire. Its output is restricted to the subset of Ada available to kernel-level code, which has no tagged types or interfaces. So an IDL interface becomes a pair of packages, not an Ada interface type.

### Constraints

- **No global namespace.** Each process sees a set of unrelated capabilities. Directory caps exist independently of each other, and there is no root or parent to walk up to.
- **Persistence.** Processes and their caps survive restores, so anything granted to a long-running job stays granted until it's revoked.
- **Revocation (ADR 0001).** The kernel provides per-grant revocation for derived caps, and membranes provide transitive revocation in user space. Petal is the first membrane user (#119).
- **Single-threaded servers.** Servers run without tasking, so anything that sits between a command and its caps must not block other work.

## Decision

### 1. A command is a procedure with a typed signature

A program's arguments are declared in IDL (section 2), and its entry point is the Ada procedure generated from them: typed arguments with modes, binding by name or position, and default values. The signature is visible to the caller without running the program.

- **The shell does the binding.** Petal resolves each actual argument against the signature, applies defaults, and reports type errors, missing files or missing permissions before the program starts, naming the argument that failed. Help text and completion come from the same signature.
- **The signature is the sandbox manifest.** The program receives exactly the capabilities its arguments resolve to and nothing else. Anything else, such as network access or launching other programs, must appear in the signature as a parameter. There is no ambient authority to fall back on.

  Amended by #1094. A command that the install launches as a persistent process, such as the screen driver, also has its program's install caps: the device caps its manifest asks for, and the installer's wiring, in fixed slots after its command endpoint. They are what a driver launched without a launch call would have, and only the install and the updater hold such a command's launch caps, so it gives no more authority than that launch did. Being a command lets an update replace it (ADR 0031, section 5): the new version is launched with `Previous` in its launch call, and has the same install caps. A command that the install saves has none.
- **Modes map to capabilities** (replaced by ADR 0012, where the type gives the right and the command commits):

  | Parameter | The program receives |
  |---|---|
  | `in File` | A read-only file cap |
  | `out File` | A write cap on a new file (see section 4) |
  | `in out File` | A read-write cap on an existing file (see section 4) |
  | `in Directory` | A lookup-only directory cap for that subtree |
  | `in out Directory` | A directory cap that can also create and modify entries |
  | `out` of a non-file type | Nothing; the value is a typed result that the shell binds to a variable |

- **Parameter types are IDL interfaces.** `in File` means "any object that implements `File`", so a pipe, a synthesised object or a remote resource can be passed wherever a file is expected.
- **Typed results.** A command returns structured values through `out` parameters, such as `stat (path => "x", size => s, modified => m)`, instead of text that the caller has to parse.
- **Standard streams are roles a command declares.** A command gets standard input, standard output or standard error only if its declaration asks for it, so a command that asks for none can do no I/O at all.
  - **Roles.** A `role` declaration names a set of caps that a command can be granted. Each standard stream is a role: `Standard_Input`, `Standard_Output` and `Standard_Error`, each holding one stream. `Standard_IO` inherits all three. A command inherits the roles it needs, so a filter inherits `Standard_IO`, and `Echo`, which only writes, inherits `Standard_Output` (it reports errors through `Fail`, below). A role with one member, named after the role, can be declared in one line, as `Standard_Output` is here:

    ```ada
    role Standard_Output : Stream_Writer;

    role Standard_IO : Standard_Input, Standard_Output, Standard_Error is
    end Standard_IO;

    command Rose.Core.Echo : Standard_Output is
       ...
    end Rose.Core.Echo;
    ```

  - **Role members are caps of interface types.** A role grants authority, and authority is a cap, so every member's type is an interface. The declaration names the interface without the `interface` keyword, and has no mode or default: a member is always a granted cap, and its interface type says what right it grants (a lookup-only `Directory`, for example, as in section 5). Settings that are not authority, such as a locale, are ordinary arguments.
  - **Roles are not interfaces.** When an interface inherits from another, it provides the parent's operations. When a command inherits a role, it receives the role's caps, which is the opposite direction. So roles are a separate kind of declaration, and a command can inherit only from roles.
  - **Inherited members are arguments.** They come first in the signature, each role once, as with parent interfaces. They are passed in the launch invocation like any other argument (section 2), and the generated main gives the streams to the run-time system, so the command uses them through `Ada.Text_IO` as now.
  - **The shell binds them by role.** When a signature includes a stream role, the shell supplies the job's corresponding stream without the user naming it. The streams cross the job's membrane like any other cap.
  - **A user can bind a role instead** (amended by #2228). The prefix `with ROLE=COMMAND`, before a command at the petal prompt, gives the command's role ROLE the cap that the command COMMAND completes with, in place of the one that petal would give, as in `with random-service=fixed_random random_test`. ROLE is written as an argument's long name is. One `with` binds at most two roles.
    - **COMMAND is started as an interpreter's command is** (#1632): with its defaults and petal's streams, in a bank of its own, which petal destroys when the command ends, so the cap is good only while the command runs.
    - **The cap is checked before anything runs.** COMMAND must complete with an `out` of the role's interface, by name, since petal knows nothing of inheritance.
    - **Not every role can be bound.** A role with a category (ADR 0021) can't, because its authority comes from the rights broker, and a binding must not get around the broker. Nor can a stream, which a redirection gives, a kernel cap, the console, or a role that petal makes for each command, such as its bank, its surface or its directories. A role that petal has nothing for, and so refuses today, can be bound.
    - **A pipeline or a background job can't bind roles yet.**

    This is how a test gives a command a fixed generator for its `Entropy.Random_Service` role (ADR 0016, section 7).
  - **Typed streams fit the same model.** A command that writes typed values (section 6) inherits a role whose output stream has that element type, so the signature says what the command can be piped to.
  - **No streams, no I/O library.** For a command that inherits none of the stream roles, the generated configuration includes `pragma Restrictions (No_Dependence => Ada.Text_IO)`, so I/O is a compile-time error, not a failure when the command runs.
  - **Failure needs no standard error.** `Fail` is the reply to the launch invocation (section 2), so a command without standard error can still report an error.
- **System caps are roles too.** Today every launched process receives caps to create endpoints, delete caps, rescind caps and create cap sets, found by position in its argument cap set. Instead, each becomes a role, so a command receives one only if it declares it:
  - **One role for each cap**, as with the streams: `Create_Endpoint`, `Delete_Cap`, `Rescind_Cap` and `Create_Cap_Set`.
  - **Each has an IDL interface type.** `Create_Cap_Set` uses the existing `Constructor` interface. Creating endpoints and deleting and rescinding caps are kernel operations, untyped today, and each gets an IDL interface.
  - **The generated main passes them to `Rose.System_Calls.Use_Capabilities`**, as it gives the streams to the run-time system, so library code that needs them works as now.
  - **The kernel implements these interfaces.** It must decode their invocations exactly as the generated code encodes them, and serve the interface cap that opens them, as it already does for `Kernel_Process`.
  - **Most commands need none of them.** A command's endpoint exists before it starts (section 2), so only a command that serves further endpoints, or manages caps, declares these roles.
- **List arguments.** A command's last positional argument may have a list type, such as `Rose.Command_Line.String_List`. It takes all remaining positional words, which can be none. At most one argument in a signature may do this. Named arguments and short options can appear anywhere among the words, so `echo -n Welcome to Rose` binds `New_Line => False` and `Arguments => ["Welcome", "to", "Rose"]`.
- **Short options.** An argument can have a short option (`Short_Name`) and, for a `Boolean`, the value the option gives it (`Short_Value`). For example, `-n` sets `New_Line` to `False`. A `Boolean` argument can also be given by name as `--name` or `--no-name`.

### 2. Commands are declared in IDL, and the main program is generated

A command is declared once, in IDL, together with its help text: a `command ... is ... end` block with the command's aspects, and one declaration for each argument, like objects in an Ada package. A command is named as a child of its package, such as `Rose.Core.Echo`, and the compiler finds the declarations it names on a list of search directories. The syntax is proposed in the IDL chapter of the book (#146) and in blancolioni/idle#2. The IDL compiler generates everything except the command's own logic.

- **The spec is generated.** For `command Echo`, the compiler writes `echo.ads`:

  ```ada
  with Rose.Command_Line;
  procedure Echo
    (New_Line  : Boolean := True;
     Arguments : Rose.Command_Line.String_List);
  ```

  The author writes only the body, `echo.adb`, in plain Ada with no argument parsing or capability handling. A body that doesn't match the IDL fails to compile, so the program and its signature can't drift apart.

- **The real entry point is a generated one-shot server.** The compiler also writes `echo_main.adb`, which is the program's `Main`:

  ```ada
  with Rose.Command_Line.Launch;
  with Echo;
  procedure Echo_Main is
     use Rose.Command_Line.Launch;
     Call : Launch_Call := Receive;   --  the one invocation the shell sends
  begin
     Echo (New_Line  => Boolean_Argument (Call, 1),
           Arguments => String_List_Argument (Call, 2));
     Complete (Call);                 --  success: the shell commits out files
  exception
     when E : others =>
        Fail (Call, E);               --  structured error: the shell discards outputs
  end Echo_Main;
  ```

  - **`Receive`** waits for the shell's single invocation. Arguments are encoded as for any IDL method call: scalars in words, strings and lists in the shared buffer, and files, directories and streams as caps. (Since ADR 0052, the call also names each of them, and `Receive` binds them by name, not by position.) Launching a command is calling a method, so decoding uses the same generated server-side code. `Receive` gives the run-time system the standard streams the command requires (section 1).
  - **The `*_Argument` functions** turn each argument into an Ada value. A cap becomes a client object of the argument's interface type, so an `in File` argument is an object implementing the Ada `File` interface (user-mode target, section 10).
  - **The shell applies defaults**, since it has the signature, so the main always receives every argument. The defaults in the generated spec only matter for Ada code that calls the procedure directly.
  - **`out` parameters** are locals in the main. Their values are returned in `Complete`.
  - **`Complete` and `Fail`** tell the shell whether to commit (section 4). An unhandled exception becomes a structured error the shell can display, not a crash with an exit code. Standard error is for diagnostic text.

- **A command receives its arguments by invocation, not at process start.** This is a deliberate choice.
  - **At start**, a command process holds only a receive cap for its command endpoint. The launcher gives the shell the matching endpoint cap.
  - **The shell then calls that endpoint** with a reply cap, sending the arguments, their caps and the standard streams the command requires. The generated main's `Receive` waits for that call, and `Complete` or `Fail` is the reply.
  - **Why:** arguments use the same encoding as every other IDL method call, decoded by the same generated server code, so there is one encoding and not two. The reply cap gives the shell its completion signal without a separate result cap. Starting a command is calling a method on it.
  - **Alternatives considered.** Passing everything at process start, as `Launch` does today with a `Capability_Array` and `Environment` bytes, saves a step. But it needs a second encoding for arguments and a separate cap for the result. Creating the process with the invocation already pending would avoid the extra step too, but it adds a special case to process creation for little gain.
  - **Cost:** one extra round trip per launch, and a short period when the process exists without its arguments. A blocking send from the shell waits until the process is ready, so there is no race.
  - **Compatibility is not a constraint.** `Launch` and the exec server change to fit this model; the current `Capability_Array` and `Environment` convention is not kept for commands.

- **The metadata goes in the executable.** The compiler also emits the signature, help text and package details as a constant in the executable, for example in a dedicated ELF section. Installing a command reads them from the executable without running it. This replaces the separate formal-arguments file that petal's `install` command takes today.

- **`Rose.Command_Line`** is a core IDL package for command-line types, starting with `String_List`. It also holds the launch support (`Rose.Command_Line.Launch`) that generated mains call.

### 3. The registry, and options the shell handles itself

- **Registry entries.** The shell's command registry maps each command, by its name and its package, to:
  - its signature: each argument's name, type, mode, default, optional short option and help text;
  - the command's summary and extended description;
  - its package: name, display name, version, copyright, licence, authors and help footer;
  - the launch cap.
- **`--help` and `--version` belong to the shell.** They are reserved, so no command may declare arguments with those names. If either appears among a command's arguments, the shell answers from the registry and launches nothing. The other arguments are ignored and not checked. Commands never see these options.
- **Help is generated**, in the layout of GNU tools: a usage line built from the signature, the command's summary, the options with each argument's help, the command's extended description, and a footer from its package with the command's name filled in.
- **Versions belong to packages.** Commands belong to a package, for example the core utilities in `Rose.Core`, which has one version and copyright. A command can override them. `--version` follows the GNU layout: the command with its package's display name and version, the copyright, the package's licence text, and who wrote the command.
- **Packages are declared in IDL.** A `package` declaration gives a package's name, display name, version, copyright, licence text and default authors, and each command is declared as a child of its package. Packages nest to any depth, like Ada child packages. Only a command's own package must be declared in IDL; its ancestors can be ordinary Ada packages, such as `Rose`. A package inherits the details it leaves out from the nearest enclosing IDL package that gives them. The IDL compiler copies the package details into each command's embedded metadata, so the registry needs nothing besides the executable.
- **Command names and visibility.** A command is registered under the last part of its name in lower case (`echo` for `Rose.Core.Echo`), unless its declaration gives another. The shell treats packages like Ada `use` clauses: with an implicit `use Rose.Core;`, the core commands can be run by name alone, any command can be run by its qualified name, such as `rose.core.echo`, without regard to case, and a name need be qualified only as far as the `use` clauses require, so `core.echo` works after `use Rose;`. Installing a command whose name is already visible from another package gives a warning, and the new command is then run by its qualified name. If two used packages make the same name visible, petal asks the user which was meant (or reports an error when not interactive), and `command debug_echo renames Debug.Echo;` gives a command another name.
- **Core commands are installed at boot.** `init` installs the core utilities package, `Rose.Core`, from the boot image, as it installs the command library today, so `echo` and the other core commands are in the registry before petal shows its first prompt.
- **`--` ends option processing**, so `echo -- --help` prints `--help`. Quoting makes no difference, since `"--help"` is the same word once the quotes are removed.

### 4. The shell owns the commit

Because the shell opens the files, it controls when changes to them become visible. (ADR 0012 makes the commit the command's, over all its `Versioned` arguments, not one argument's mode.)

- **`out File`:** the program writes a new, unnamed object. The shell binds it to the target name only if the program exits successfully. A program that fails or crashes leaves the old contents, or no file, behind.
- **`in out File`:** the program works on a copy-on-write version. The shell commits it on success and discards it otherwise.
- **Mechanism.** This is left to the file system and persistence work. Copy-on-write object versions are preferred over write-to-temporary-then-rename, since the persistence layer already tracks page versions.

### 5. Directories are independent capabilities

- **The shell's environment is a table of named directory caps**, such as `home`, `projects` and `scratch`, instead of a root and a working directory. A path like `projects/rose/README` is resolved by walking from the `projects` cap. There is no `..` above the cap.
- **Programs that find their files as they run get a directory grant.** A build tool that reads a config file and then works out which sources it needs takes `in Directory` or `in out Directory` for the subtree, not a list of files.
- **Grants are attenuated.** Read-only lookup, create-and-modify, and "no subdirectories" are distinct grants. The IDL should split `Directory` so the type itself gives the right: a lookup-only `Directory`, and a separate interface that adds `Create_File` and `Create_Directory`. Narrower grants come from derive (ADR 0001, layer 1) or from a membrane filtering methods (ADR 0001, layer 2).

### 6. Streams carry typed values with nominal interfaces

- **The element type of a stream is an IDL type.** A listing command produces a stream of `File_Info` values, and `sort size` consumes a stream of anything that implements an interface with a `size` field.
- **Nominal, not structural.** A value conforms to an interface only when its type declares that it does. Two fields that share a name and type but differ in meaning (size in bytes vs. in blocks, local time vs. UTC) can't be matched by accident.
- **Retroactive conformance.** A third party, or the user's shell configuration, can declare that an existing type implements an interface, with a field mapping if the names differ. Nobody has to wait for the upstream tool to change.
- **Explicit structural cast.** At the point of use, `ls | as File_Info | sort size` asks the shell to match by shape for that one pipeline. This can't happen silently.
- **Namespaced, versioned interfaces.** Interfaces live in namespaces and carry versions, for example `core.File_Info@2`, so they can change without breaking consumers of older versions. A small core set covers the common cases.
- **Units in the type system.** Core types include quantities such as `Bytes` and `Duration` instead of bare integers.
- **Text fallback.** Every IDL type has a canonical text rendering, generated by the IDL compiler, so untyped tools and plain byte streams (`Stream_Reader` and `Stream_Writer`) still work.

### 7. Separate channels for data, errors and progress

A command has three output paths: `out` parameters for its result, a typed stream for bulk data, and a structured error channel. Errors are IDL values, not text on stderr with an integer exit code. Progress reporting and cancellation are part of the protocol between shell and command.

### 8. Background jobs are explicit and return a handle

- **Opt-in.** A command runs in the background only when asked, with a trailing `&` or similar.
- **A handle, not a job number.** Starting a background job returns a value that can be awaited, piped from later, queried or cancelled.
- **Outliving the session is a capability.** A job that should keep running after the session ends needs an explicit grant, so long-lived processes can't happen by accident. The shell can list each job's caps.

Amended by #142. A background job is a single command, named, run by `stage`, which tells petal when it ends:

- **`&` ends the line, and names the job.** `dial &clock` runs `dial` in the background as the job `clock`. A bare `&` names the job after its command: `dial`, then `dial-2`, `dial-3` while the earlier ones are still listed. A name already in use is refused. Until petal has values, the name is the handle.
- **The job runs under `stage`,** as a pipeline's early stages do (ADR 0055, section 2). Stage makes the launch call in petal's place, so petal goes back to the prompt at once. The job and its stage are launched in a sub-bank of petal's own, one per job, so the job is still the session's (ADR 0015, section 4), and destroying that bank cancels the job and whatever it launched.
- **Stage reports the end by calling petal.** Petal makes one endpoint for the ends of its jobs, and gives each job's stage a cap for it with an identifier of its own. When the command ends, stage calls that cap with the command's reply: its status, and its message if it failed. The kernel tells petal the identifier of the cap that was called, so petal knows which job ended, and a job can't speak for another.
- **An ended job waits in the endpoint's queue until petal collects it.** Stage blocks in its call until petal receives it, so the kernel's queue of waiting callers is the list of ended jobs, and petal needs no signal and no query to find them. Petal replies to each call it receives, and the stage then exits.
- **Petal collects before each line it runs,** typed or from a script. It receives on the endpoint without blocking until the kernel answers `Request_Would_Block`, and reports each job it receives: `clock: completed`, or `clock: failed: ` and the command's message.
- **Petal receives on the endpoint only before each line and in `wait`.** While it reads a line, or waits for a command in the foreground, an ended job's stage stays blocked in its call, and petal reports it at the next line. The command itself has ended by then: a command that releases its own surface, as `dial` does when its window closes, takes its tile with it at once.
- **Built-in commands manage jobs:**
  - `jobs` lists the jobs, with their names and command lines.
  - `wait NAME` receives on the endpoint, blocking, until NAME's stage calls. Other jobs that end first are reported as they arrive. `wait` alone waits until every job has ended.
  - `cancel NAME` destroys the job's bank, which ends the job and its stage at once, and reports it as cancelled.
- **What the job was given lasts as long as the job.** Petal keeps, with each job, what it would release when a command ends: its surface (#1330), its grants, its network caps, the job's bank, and its stage. It releases them when it collects the job, or cancels it.
- **What a background job can't have yet.** Each is refused with a message when the line is run, before anything is launched:
  - a pipeline, or `>` and `>>` (their commit waits for the command, ADR 0055, section 4);
  - standard input, which would take the user's keys;
  - the `Console` role;
  - records written to the console, which need the text adapter (#1217);
  - files that petal opens for it: a reader for an `in Reader` argument, such as `cat FILE`, or a version for an `in Transactional_Writable_File` argument, since petal releases them when the launch returns.

  Text written to standard output goes to the console, mixed with whatever runs in the foreground.
- **Jobs end with the session.** When petal ends, its bank is destroyed, and the jobs' banks with it.
- **Follow-ups:** a job that outlives the session; piping from a job after it has started; asking a job to stop before it is cancelled (ADR 0006's `Terminate`); and hearing of a job's end while petal is blocked reading a line, which needs pausable calls (ADR 0006, section 5) and a signal to wake petal. The endpoint would still say which job ended.
- **Restore.** Petal's jobs, their stages, and stages waiting in the endpoint's queue are all in the checkpoint, so after a restore the same petal still has its jobs. This answers the open question for the session's jobs. Jobs that outlive the session are still open.

Amended by #1969. `stage` is gone. A job's launch call is made by a runner, a task in petal (ADR 0055, section 2, as amended), and only the job's command is launched in the job's sub-bank.

- **The runner reports the end to petal itself.** It puts the command's reply, with the job's identifier, in a queue in petal that holds 32 ends, and wakes petal if it is waiting in `wait`. A runner whose report finds the queue full waits for room. Petal's endpoint for the ends of its jobs, and the caps for it, are gone.
- **Petal collects from the queue** before each line it runs, and in `wait`, which waits until a runner reports. The reports are as before.
- **`cancel NAME` destroys the job's bank,** which ends the command. Its runner's call fails, and its report, which no job has the identifier of any more, is dropped.
- **Petal runs at most 16 jobs and stages at once,** since each has a runner. A job that needs another is refused with `too many stages and jobs running`.
- **Restore.** The runners, and the reports in the queue, are in petal's checkpointed state.

### 9. One membrane per job

Each command runs inside its own membrane (#118, #119). Its arguments, and every cap it obtains through them, such as a file looked up through a directory grant, cross that membrane. Ending or killing the job revokes the membrane, which takes away everything the job reached. This is the per-job revocation that ADR 0001 assigns to petal.

### 10. The IDL compiler is rewritten with two targets

The language features above need the IDL compiler to do more than it does now, so it will be rewritten rather than extended, and built with Alire instead of alix.

- **Kernel target.** This produces the current style of output: client and server packages in the restricted Ada subset, with no tagged types or interfaces. Kernel-level code keeps using it.
- **User-mode target.** This uses the full Ada language. An IDL interface becomes an Ada interface type, and its implementations become tagged types, so `in File` accepts any object that implements `File`, and typed streams can be generic over their element type.
- **Language additions:**
  - command declarations: argument declarations with modes, defaults, short options and list arguments, help text and package details, generating the spec, the main program and the embedded metadata (section 2)
  - roles: named sets of caps that commands inherit, starting with the standard streams (section 1)
  - record types for stream elements
  - namespaces and versions
  - unit types
  - error types
  - conformance declarations
  - generated text renderings

## Consequences

**Benefits**
- Commands are plain Ada procedures. Argument parsing, `--help` and `--version` are written once, in the shell and the IDL compiler, not in every command.
- Sandboxing needs no separate manifest: a command gets exactly what its signature names, and the shell checks arguments before anything runs.
- Failed commands can't leave half-written output.
- Pipelines pass typed values with a deliberate claim about what they mean, while untyped tools still work through text.
- A job's access is revoked when the job ends, including access it obtained along the way.
- One IDL source defines kernel interfaces, user-mode interfaces, command signatures and stream element types.

**Costs**
- **The IDL compiler is a rewrite**, with a second code generator, a larger language, and generated main programs.
- **Executables carry metadata.** The executable format and the installer need an agreed place for command metadata.
- **Interfaces need owners.** Someone has to define and evolve the core interfaces, and retroactive conformance adds a place where mappings can be wrong.
- **Commit needs file system support** for copy-on-write versions and binding a new object to a name.
- **Membrane cost per job.** Every call a command makes through its grants takes an extra hop through its membrane (see ADR 0001 for the costs and limits).
- **Directory interfaces change.** Splitting `Directory` breaks its current users.

## Open questions

- **Arrays of files and globs.** `in array of File` with the shell expanding a glob works for small sets. Large sets need lazy opening, or they use up the caps and handles they're given.
- **Overloading.** Allowing `copy (File, File)` alongside `copy (Directory, Directory)` is useful, but the rules for choosing between them must be simple enough for a user at the prompt to predict.
- **Attenuation.** Should narrower directory grants come mainly from separate IDL types, from derive, or from membrane filters? Each has different costs for persistence and checks.
- **Text rendering.** What should the canonical text format be, and should it round-trip?
- **Background jobs across restores.** How does a user find and reconnect to their jobs after a restore?
- **Creating an endpoint returns two caps**, the endpoint cap and, when asked, a receive cap. Its IDL interface needs `out` cap parameters (blancolioni/idle#19), or two operations.

## Follow-up work

- Rewrite the IDL compiler with kernel and user-mode targets, built with Alire (blancolioni/idle#1).
- Add command declarations to IDL: generate the spec, the main program and the embedded metadata, `package` declarations whose details are copied into each command's metadata, and roles, starting with the standard streams (blancolioni/idle#2).
- Add the `Rose.Command_Line` package, with `String_List` and the launch support that generated mains call (#156).
- Change `Launch` and the exec server so a command process starts with only a receive cap for its command endpoint, and the launcher returns the matching endpoint cap to the shell (#143).
- Petal: a command registry that reads metadata from executables, handles `--help`, `--version` and `--`, binds arguments to signatures, and launches external commands with exactly the caps their arguments resolve to (#138). The built-in `echo` is removed in the same change, and `echo` becomes the first external command, installed at boot by `init` as part of the core utilities package, `Rose.Core`.
- Define IDL interfaces for the kernel's system caps (creating endpoints, deleting and rescinding caps), implement them in the kernel, and declare the system cap roles (#162).
- Split the `Directory` interface into lookup and create-and-modify parts (#139).
- Define the core stream interfaces (`core.File_Info` and similar) and unit types (#140).
- Shell-owned commit for `out` and `in out` files, with the file system and persistence layers (#141).
- Background job handles in petal (#142).
