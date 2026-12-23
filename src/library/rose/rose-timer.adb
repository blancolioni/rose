with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Time.Timer.Client;
with Rose.Threads;
with Rose.Words;

package body Rose.Timer is

   Service : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Opened  : Boolean := False;

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Set a timer of Milliseconds that invokes Signal, for Rose.Threads,
   --  which has no client of its own.

   -------------
   -- Is_Open --
   -------------

   function Is_Open return Boolean is
   begin
      return Opened;
   end Is_Open;

   ----------
   -- Open --
   ----------

   procedure Open (Timer : Rose.Capabilities.Capability) is
   begin
      Rose.Interfaces.Time.Timer.Client.Open (Service, Timer);
      Opened := True;
      Rose.Threads.Use_Timer (Set_Timer'Access);
   end Open;

   ---------------
   -- Set_Timer --
   ---------------

   function Set_Timer
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                 Service.Set_Timer (Milliseconds, Signal);
   begin
      return Handle.Cap_Cap;
   end Set_Timer;

end Rose.Timer;
