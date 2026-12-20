with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Shared_Regions;
with Rose.Words;

with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;
with Rose.System_Calls.Own_Bank;

with Tests.Registry;

package body Tests.Shared_Regions is

   use Rose.Words;
   use type Rose.Capabilities.Capability;
   use type System.Address;

   Page_Size : constant := 4096;
   Pages     : constant := 2;

   type Word_Array is array (1 .. Pages * Page_Size / 4) of Word_32
     with Volatile_Components;

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": " & Message);
      return False;
   end Fail;

   --------------------------
   -- Released_Region_Test --
   --------------------------

   function Released_Region_Test return Boolean is
      package Probes renames
        Rose.Interfaces.Processes.Interrupt_Probe.Client;

      Region_Marker : constant Word_32 := 16#1297_0001#;
      --  What the probe's Map_Region writes.
   begin
      Ada.Text_IO.Put ("Released region test");

      if Tests.Registry.Bank = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no bank)");
         return True;
      end if;

      declare
         Bank     : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
                      Tests.Registry.Bank_Client.all;
         Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class
         renames Tests.Registry.Launcher ("process_probe").all;
         Control  : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
         Region   : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                      Bank.Reserve_Storage (Page_Size);
         Probe    : Probes.Interrupt_Probe_Client;
         Passed   : Boolean := True;
      begin
         Probe.Open (Control.Published_Interface);
         Probe.Map_Region (Region.Region_Access_Cap);

         if Probe.Read_Region /= Region_Marker then
            Passed := Fail ("the probe didn't see its write");
            Region.Release;
         else
            Region.Release;

            --  The store raises mem's signal before Release returns, and
            --  mem takes its signals before the next call it receives,
            --  so by the time it gets the probe's Add_Segment, it has
            --  dropped the probe's first segment. Had it not, it would
            --  refuse the second, which overlaps the first. The probe
            --  doesn't read the dropped pages: a fault there would stop
            --  it until it is destroyed.

            declare
               Fresh : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                         Bank.Reserve_Storage (Page_Size);
            begin
               if Probe.Remap_Region (Fresh.Region_Access_Cap) /= 1 then
                  Passed := Fail ("mem still maps the released region");
               elsif Probe.Read_Region /= 0 then
                  Passed := Fail ("the new region isn't the one mapped");
               end if;
               Fresh.Release;
            end;
         end if;

         Control.Destroy;
         return Passed;
      end;
   end Released_Region_Test;

   -------------------------
   -- Shared_Regions_Test --
   -------------------------

   function Shared_Regions_Test return Boolean is
      use System.Storage_Elements;
   begin
      Ada.Text_IO.Put ("Shared regions test");

      if Tests.Registry.Bank = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no bank)");
         return True;
      end if;

      declare
         Bank   : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
                    Tests.Registry.Bank_Client.all;
         Region : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                    Bank.Reserve_Storage (Pages * Page_Size);
         First_Address  : constant System.Address :=
                            Rose.Shared_Regions.Map (Region);
         Second_Address : constant System.Address :=
                            Rose.Shared_Regions.Map (Region);
         Size   : constant Integer_Address := Pages * Page_Size;
         First  : Word_Array with Import, Address => First_Address;
         Second : Word_Array with Import, Address => Second_Address;
         Passed : Boolean := True;
      begin
         if To_Integer (Second_Address) < To_Integer (First_Address) + Size
           and then To_Integer (First_Address) < To_Integer (Second_Address)
             + Size
         then
            Passed := Fail ("the two mappings overlap");
         else
            First (1) := 16#5EED_0011#;
            Second (Word_Array'Last) := 16#5EED_0012#;
            if Second (1) /= 16#5EED_0011#
              or else First (Word_Array'Last) /= 16#5EED_0012#
            then
               Passed := Fail ("the mappings don't share their pages");
            end if;
         end if;

         --  The first mapping's address is free again, and is the first
         --  that fits.

         Rose.Shared_Regions.Unmap (First_Address);
         declare
            Again : constant System.Address :=
                      Rose.Shared_Regions.Map (Region);
         begin
            if Passed and then Again /= First_Address then
               Passed := Fail ("an unmapped address isn't used again");
            end if;
            Rose.Shared_Regions.Unmap (Again);
         end;

         begin
            Rose.Shared_Regions.Unmap (First_Address);
            if Passed then
               Passed := Fail ("unmapping it twice doesn't raise");
            end if;
         exception
            when Rose.Shared_Regions.Mapping_Error =>
               null;
         end;

         Rose.Shared_Regions.Unmap (Second_Address);
         Region.Release;
         return Passed;
      end;
   end Shared_Regions_Test;

end Tests.Shared_Regions;
