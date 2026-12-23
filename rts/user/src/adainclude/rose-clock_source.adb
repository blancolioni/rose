package body Rose.Clock_Source is

   The_Source    : Reader := null;
   The_Monotonic : Reader := null;
   The_Waiter    : Waiter := null;

   --------------
   -- Can_Wait --
   --------------

   function Can_Wait return Boolean is
   begin
      return The_Waiter /= null and then The_Monotonic /= null;
   end Can_Wait;

   -------------------
   -- Has_Monotonic --
   -------------------

   function Has_Monotonic return Boolean is
   begin
      return The_Monotonic /= null;
   end Has_Monotonic;

   ----------------
   -- Has_Source --
   ----------------

   function Has_Source return Boolean is
   begin
      return The_Source /= null;
   end Has_Source;

   ---------------
   -- Monotonic --
   ---------------

   function Monotonic return Rose.Words.Word_64 is
   begin
      if The_Monotonic = null then
         raise Program_Error with "the clock has not been opened";
      end if;
      return The_Monotonic.all;
   end Monotonic;

   --------------
   -- Realtime --
   --------------

   function Realtime return Rose.Words.Word_64 is
   begin
      if The_Source = null then
         raise Program_Error with "the clock has not been opened";
      end if;
      return The_Source.all;
   end Realtime;

   ---------
   -- Set --
   ---------

   procedure Set (Source : Reader) is
   begin
      The_Source := Source;
   end Set;

   -------------------
   -- Set_Monotonic --
   -------------------

   procedure Set_Monotonic (Source : Reader) is
   begin
      The_Monotonic := Source;
   end Set_Monotonic;

   ----------------
   -- Set_Waiter --
   ----------------

   procedure Set_Waiter (Wait : Waiter) is
   begin
      The_Waiter := Wait;
   end Set_Waiter;

   ----------------
   -- Wait_Until --
   ----------------

   procedure Wait_Until (Deadline : Rose.Words.Word_64) is
   begin
      if not Can_Wait then
         raise Program_Error
           with "a delay needs the Time.Clock_Service and "
           & "Time.Timer_Service roles";
      end if;
      The_Waiter.all (Deadline);
   end Wait_Until;

end Rose.Clock_Source;
