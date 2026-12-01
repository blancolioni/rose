package body Z_Machine.Stacks is

   procedure Check_Value (Stack : Call_Stack);
   --  Raises Machine_Error if the current routine has pushed nothing.

   procedure Check_Local
     (Stack  : Call_Stack;
      Number : Local_Number);
   --  Raises Machine_Error if the current routine hasn't got local Number.

   -----------------
   -- Check_Local --
   -----------------

   procedure Check_Local
     (Stack  : Call_Stack;
      Number : Local_Number)
   is
   begin
      if Number = 0
        or else Number > Stack.Frames (Stack.Frame_Top).Local_Count
      then
         raise Machine_Error with
           "local" & Local_Number'Image (Number)
           & " of a routine with"
           & Local_Number'Image (Stack.Frames (Stack.Frame_Top).Local_Count)
           & " locals";
      end if;
   end Check_Local;

   -----------------
   -- Check_Value --
   -----------------

   procedure Check_Value (Stack : Call_Stack) is
   begin
      if Stack.Value_Top <= Stack.Frames (Stack.Frame_Top).Value_Base then
         raise Machine_Error with "the evaluation stack is empty";
      end if;
   end Check_Value;

   -----------
   -- Clear --
   -----------

   procedure Clear (Stack : out Call_Stack) is
   begin
      Stack.Value_Top := 0;
      Stack.Frame_Top := 0;
      Stack.Frames (0) := (others => <>);
   end Clear;

   -----------
   -- Local --
   -----------

   function Local
     (Stack  : Call_Stack;
      Number : Local_Number)
      return Word
   is
   begin
      Check_Local (Stack, Number);
      return Stack.Frames (Stack.Frame_Top).Locals (Number);
   end Local;

   ---------
   -- Pop --
   ---------

   procedure Pop
     (Stack : in out Call_Stack;
      Value : out Word)
   is
   begin
      Check_Value (Stack);
      Value := Stack.Values (Stack.Value_Top);
      Stack.Value_Top := Stack.Value_Top - 1;
   end Pop;

   ---------------
   -- Pop_Frame --
   ---------------

   procedure Pop_Frame
     (Stack : in out Call_Stack;
      Item  : out Frame)
   is
   begin
      Item := Stack.Frames (Stack.Frame_Top);
      Stack.Value_Top := Item.Value_Base;
      Stack.Frame_Top := Stack.Frame_Top - 1;
   end Pop_Frame;

   ----------
   -- Push --
   ----------

   procedure Push
     (Stack : in out Call_Stack;
      Value : Word)
   is
   begin
      if Stack.Value_Top = Max_Values then
         raise Machine_Error with "the evaluation stack is full";
      end if;
      Stack.Value_Top := Stack.Value_Top + 1;
      Stack.Values (Stack.Value_Top) := Value;
   end Push;

   ----------------
   -- Push_Frame --
   ----------------

   procedure Push_Frame
     (Stack : in out Call_Stack;
      Item  : Frame)
   is
   begin
      if Stack.Frame_Top = Max_Frames then
         raise Machine_Error with "routine calls are nested too deeply";
      end if;
      Stack.Frame_Top := Stack.Frame_Top + 1;
      Stack.Frames (Stack.Frame_Top) := Item;
      Stack.Frames (Stack.Frame_Top).Value_Base := Stack.Value_Top;
   end Push_Frame;

   -----------------
   -- Replace_Top --
   -----------------

   procedure Replace_Top
     (Stack : in out Call_Stack;
      Value : Word)
   is
   begin
      Check_Value (Stack);
      Stack.Values (Stack.Value_Top) := Value;
   end Replace_Top;

   ---------------
   -- Set_Local --
   ---------------

   procedure Set_Local
     (Stack  : in out Call_Stack;
      Number : Local_Number;
      Value  : Word)
   is
   begin
      Check_Local (Stack, Number);
      Stack.Frames (Stack.Frame_Top).Locals (Number) := Value;
   end Set_Local;

   ---------
   -- Top --
   ---------

   function Top (Stack : Call_Stack) return Word is
   begin
      Check_Value (Stack);
      return Stack.Values (Stack.Value_Top);
   end Top;

end Z_Machine.Stacks;
