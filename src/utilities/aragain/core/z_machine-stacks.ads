package Z_Machine.Stacks is

   pragma Pure;

   --  The routine call stack and the evaluation stack (standard, section
   --  6.3 and 6.4). They are one record with no pointers, so that a
   --  snapshot copies them by assignment.

   Max_Values : constant := 1024;
   Max_Frames : constant := 256;

   subtype Local_Number is Natural range 0 .. 15;

   type Local_Array is array (1 .. 15) of Word;

   type Frame is record
      Return_PC      : Address := 0;
      Store_Variable : Byte := 0;
      Locals         : Local_Array := (others => 0);
      Local_Count    : Local_Number := 0;
      Value_Base     : Natural := 0;
   end record;
   --  A routine's frame. Value_Base is the depth of the evaluation stack
   --  when it was called: it can't pop below that, and the stack goes
   --  back to it when it returns.

   type Call_Stack is private;

   procedure Clear (Stack : out Call_Stack);
   --  Empty both stacks, leaving the main routine's frame, which has no
   --  locals.

   procedure Push
     (Stack : in out Call_Stack;
      Value : Word);

   procedure Pop
     (Stack : in out Call_Stack;
      Value : out Word);

   function Top (Stack : Call_Stack) return Word;

   procedure Replace_Top
     (Stack : in out Call_Stack;
      Value : Word);
   --  Pop, Top and Replace_Top raise Machine_Error if the current routine
   --  has pushed nothing; Push if the stack is full.

   function Depth (Stack : Call_Stack) return Natural;
   --  The number of frames above the main routine's.

   function Current (Stack : Call_Stack) return Frame;

   function Local
     (Stack  : Call_Stack;
      Number : Local_Number)
      return Word;

   procedure Set_Local
     (Stack  : in out Call_Stack;
      Number : Local_Number;
      Value  : Word);
   --  Local and Set_Local raise Machine_Error if the current routine
   --  hasn't got local Number.

   procedure Push_Frame
     (Stack : in out Call_Stack;
      Item  : Frame);
   --  Call a routine. Its Value_Base is set here.

   procedure Pop_Frame
     (Stack : in out Call_Stack;
      Item  : out Frame)
     with Pre => Depth (Stack) > 0;
   --  Return from a routine.

private

   type Value_Array is array (1 .. Max_Values) of Word;
   type Frame_Array is array (0 .. Max_Frames) of Frame;

   type Call_Stack is record
      Values     : Value_Array := (others => 0);
      Value_Top  : Natural range 0 .. Max_Values := 0;
      Frames     : Frame_Array;
      Frame_Top  : Natural range 0 .. Max_Frames := 0;
   end record;

   function Depth (Stack : Call_Stack) return Natural
   is (Stack.Frame_Top);

   function Current (Stack : Call_Stack) return Frame
   is (Stack.Frames (Stack.Frame_Top));

end Z_Machine.Stacks;
