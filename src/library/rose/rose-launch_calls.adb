with System.Storage_Elements;

with Rose.System_Calls;

package body Rose.Launch_Calls is

   use System.Storage_Elements;

   Names : Rose.Launch_Manifests.Writer;

   Buffer : Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  The buffer of the call, which the kernel shares with the command
   --  page by page.

   --------------
   -- Add_Name --
   --------------

   procedure Add_Name
     (Kind : Rose.Launch_Manifests.Entry_Kind;
      Name : String)
   is
   begin
      Rose.Launch_Manifests.Add (Names, Kind, Name);
   end Add_Name;

   --------------
   -- Send_Cap --
   --------------

   procedure Send_Cap
     (Params : in out Rose.Invocation.Invocation_Record;
      Name   : String;
      Cap    : Rose.Capabilities.Capability)
   is
   begin
      Add_Name (Rose.Launch_Manifests.Cap_Entry, Name);
      Rose.System_Calls.Send_Cap (Params, Cap);
   end Send_Cap;

   ----------------
   -- Send_Names --
   ----------------

   procedure Send_Names (Params : in out Rose.Invocation.Invocation_Record)
   is
      Last : Storage_Offset := 0;
   begin
      if not Rose.Launch_Manifests.Overflowed (Names) then
         Rose.Launch_Manifests.Put_Item (Names, Buffer, Last);
      end if;
      if Last > 0 then
         Rose.System_Calls.Send_Buffer
           (Params, Last, Buffer'Address, False);
      end if;
   end Send_Names;

   ---------------
   -- Send_Word --
   ---------------

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Name   : String;
      Value  : Rose.Words.Word)
   is
   begin
      Add_Name (Rose.Launch_Manifests.Word_Entry, Name);
      Rose.System_Calls.Send_Word (Params, Value);
   end Send_Word;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      Rose.Launch_Manifests.Clear (Names);
   end Start;

end Rose.Launch_Calls;
