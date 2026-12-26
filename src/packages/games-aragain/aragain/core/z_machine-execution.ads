with Z_Machine.IO;

private with Z_Machine.Memory;
private with Z_Machine.Random;
private with Z_Machine.Snapshots;
private with Z_Machine.Stacks;

package Z_Machine.Execution is

   --  The machine itself: the decoder and the version 3 opcodes
   --  (standard, sections 4, 14 and 15).

   type Machine is limited private;

   procedure Start
     (Item  : in out Machine;
      Story : Byte_Array;
      Seed  : Positive);
   --  Load the story file Story, ready to run from its first instruction.
   --  Seed starts the random number generator. Raises Machine_Error if
   --  Story isn't a version 3 story.

   function Is_Running (Item : Machine) return Boolean;
   --  True after Start, until the story quits.

   procedure Run
     (Item   : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class)
     with Pre => Is_Running (Item);
   --  Run the story until it quits. Raises Machine_Error, with the
   --  address of the instruction, if it does something the standard
   --  doesn't allow.

private

   Max_Tables : constant := 16;

   type Table_Array is array (1 .. Max_Tables) of Address;

   type Machine is limited record
      Story       : Z_Machine.Memory.Story_Memory;
      Stack       : Z_Machine.Stacks.Call_Stack;
      PC          : Address := 0;
      Start_PC    : Address := 0;
      Generator   : Z_Machine.Random.Generator;
      Saved       : Z_Machine.Snapshots.Snapshot;
      Tables      : Table_Array := (others => 0);
      Table_Count : Natural range 0 .. Max_Tables := 0;
      Screen_On   : Boolean := True;
      Running     : Boolean := False;
   end record;
   --  Start_PC is the address of the instruction being run, for messages.
   --  Tables are the memory tables that output stream 3 writes to, the
   --  last the current one. While there are any, nothing goes to the
   --  screen. Screen_On is output stream 1.

   function Is_Running (Item : Machine) return Boolean
   is (Item.Running);

end Z_Machine.Execution;
