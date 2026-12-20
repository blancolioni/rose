with Ada.Exceptions;

package body Rose.Unsaved_Memory.Stacks is

   use System.Storage_Elements;

   Address_Bytes : constant := Standard'Address_Size / 8;

   type Call_Frame is
      record
         Entry_Point : System.Address;
         Self        : System.Address;
         Stack_Top   : System.Address;
         Work        : Work_Procedure;
         Argument    : System.Address;
         Failed      : Boolean;
         Failure     : Ada.Exceptions.Exception_Occurrence;
      end record;
   --  The code that changes the stack (Call_On_Stack) reads the first
   --  three, at these offsets: the procedure to call on the new stack
   --  (Run), its argument (the frame's own address), and the address just
   --  past the stack's end. Run reads the rest.

   for Call_Frame use
      record
         Entry_Point at 0 range 0 .. Standard'Address_Size - 1;
         Self        at Address_Bytes range 0 .. Standard'Address_Size - 1;
         Stack_Top   at 2 * Address_Bytes
           range 0 .. Standard'Address_Size - 1;
      end record;

   procedure Call_On_Stack (Frame : in out Call_Frame);
   --  Move to the stack that ends at Frame.Stack_Top, call
   --  Frame.Entry_Point (Frame.Self) there, and move back. It is
   --  assembler, so its body is the architecture's (#1767).

   procedure Run (Frame_Address : System.Address)
     with Convention => C;
   --  Call Work (Argument) for the Call_Frame at Frame_Address, and keep
   --  any exception it raises in the frame.

   ----------
   -- Call --
   ----------

   procedure Call
     (Work       : not null Work_Procedure;
      Argument   : System.Address;
      Stack_Size : System.Storage_Elements.Storage_Count :=
        Default_Stack_Size)
   is
      Base  : constant System.Address := Allocate (Stack_Size);
      Frame : Call_Frame;
   begin
      Frame.Entry_Point := Run'Address;
      Frame.Self := Frame'Address;
      Frame.Stack_Top := Base + Stack_Size;
      Frame.Work := Work;
      Frame.Argument := Argument;
      Frame.Failed := False;

      Call_On_Stack (Frame);

      declare
         Stack : Storage_Array (1 .. Stack_Size)
           with Import, Volatile, Address => Base;
      begin
         Stack := (others => 0);
      end;
      Release (Base);

      if Frame.Failed then
         Ada.Exceptions.Reraise_Occurrence (Frame.Failure);
      end if;
   end Call;

   -------------------
   -- Call_On_Stack --
   -------------------

   procedure Call_On_Stack (Frame : in out Call_Frame) is separate;

   ---------
   -- Run --
   ---------

   procedure Run (Frame_Address : System.Address) is
      Frame : Call_Frame
        with Import, Address => Frame_Address;
   begin
      Frame.Work (Frame.Argument);
   exception
      when E : others =>
         Frame.Failed := True;
         Ada.Exceptions.Save_Occurrence (Frame.Failure, E);
   end Run;

end Rose.Unsaved_Memory.Stacks;
