with Rose.Capabilities;
with Rose.Server;
with Rose.Signals;

with Rose.Interfaces.Common.Named.Server;

package body Probe_Server is

   --  The object and the context are the package's, at library level, as
   --  the server keeps access values to them.

   Context : Rose.Server.Server_Context;

   Handling    : Boolean := False;
   --  The probe has registered its Terminate handler.

   Terminating : Boolean := False;
   --  The handler has run.

   Done        : Boolean := False;
   --  The probe has said that it is terminating, and stops serving.

   procedure On_Terminate;
   --  The handler of Terminate.

   type Probe_Object is
     limited new Rose.Interfaces.Common.Named.Server.Named_Interface
   with null record;

   overriding function Named_Cap
     (Item : in out Probe_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Common.Named.Server.Cap_Of (Context, Item));

   overriding function Name (Item : in out Probe_Object) return String;

   Probe : aliased Probe_Object;

   ----------
   -- Name --
   ----------

   overriding function Name (Item : in out Probe_Object) return String is
      pragma Unreferenced (Item);
   begin
      if Terminating then
         Done := True;
         return "terminating";
      end if;

      if not Handling then
         Rose.Server.Set_Signal_Handler
           (Context, Rose.Signals.Terminate_Signal, On_Terminate'Access);
         Handling := True;
      end if;

      return "probe";
   end Name;

   ------------------
   -- On_Terminate --
   ------------------

   procedure On_Terminate is
   begin
      Terminating := True;
   end On_Terminate;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Interfaces.Common.Named.Server.Publish (Context, Probe'Access);
      loop
         Rose.Server.Receive_Message (Context);
         exit when Done;
      end loop;
   end Start_Server;

end Probe_Server;
