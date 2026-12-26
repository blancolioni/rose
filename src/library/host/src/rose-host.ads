with Rose.Capabilities;

package Rose.Host is

   --  Commands built for the host's own Ada run-time, to test them
   --  without booting Rose (#1101). idle --target host generates a
   --  command's main, which binds the command line with
   --  Rose.Command_Line.Host and passes each interface argument and role
   --  member as an object of its host backing: a type in a child of this
   --  package that implements the interface's object type over the host's
   --  files, streams and clock. interfaces/host-backings.txt lists them.
   --
   --  A backing fails a call by raising
   --  Rose.Interfaces.Objects.Invocation_Error, as a client does when its
   --  server fails the call. Its Open, which binds an argument, raises
   --  Rose.Command_Line.Command_Failed with petal's message when the
   --  argument names nothing it can open, since petal would fail the
   --  command. Nothing here is a cap. A cap function of a directory or
   --  file gives Given_Cap once it is opened, and the null cap before,
   --  so that a command can tell an interface argument that defaults to
   --  null and wasn't given, which the main never opens, by its cap, as
   --  it does on Rose (#2301). Every other cap function gives the null
   --  cap.

   Given_Cap : constant Rose.Capabilities.Capability := 1;
   --  Not a cap: only something other than the null cap, which nothing
   --  on the host invokes.

end Rose.Host;
