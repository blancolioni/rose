with System.Storage_Elements;

with Rose.Limits;
with Rose.Words;

with Rose.Interfaces.Processes.Heap.Client;

package body Restore.Heap is

   use Rose.Interfaces.Processes.Heap.Client;
   use type Rose.Words.Word;

   Client      : Heap_Client;
   Is_Open     : Boolean := False;
   Base_Page   : Rose.Words.Word := 0;
   --  The heap's first page.
   Have_Pages  : Natural := 0;
   --  The pages the heap has: its bound is Base_Page + Have_Pages.
   Top         : Natural := 0;
   --  The bytes reserved, from the start of the heap.

   Alignment : constant := 16;

   -------------
   -- Current --
   -------------

   function Current return Mark is (Mark (Top));

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Heap_Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
   begin
      if Heap_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Open (Client, Heap_Cap);
      Base_Page := Current_Bound (Client);
      Is_Open := not Has_Error and then Base_Page /= 0;
   end Initialize;

   -------------
   -- Release --
   -------------

   procedure Release (To : Mark) is
   begin
      if Natural (To) < Top then
         Top := Natural (To);
      end if;
   end Release;

   -----------------
   -- Release_All --
   -----------------

   procedure Release_All is
   begin
      Top := 0;
   end Release_All;

   -------------
   -- Reserve --
   -------------

   procedure Reserve
     (Bytes   : Natural;
      Address : out System.Address;
      Success : out Boolean)
   is
      use System.Storage_Elements;
      Page_Size : constant := Rose.Limits.Page_Size;
      Start     : constant Natural :=
                    (Top + Alignment - 1) / Alignment * Alignment;
   begin
      Address := System.Null_Address;
      Success := False;

      if not Is_Open or else Bytes > Natural'Last - Start - Page_Size then
         return;
      end if;

      declare
         New_Top : constant Natural := Start + Bytes;
         Pages   : constant Natural := (New_Top + Page_Size - 1) / Page_Size;
      begin
         if Pages > Have_Pages then

            --  The memory server leaves the bound where it was if it
            --  can't move it, past the heap's limit.

            Request_New_Bound (Client, Base_Page + Rose.Words.Word (Pages));
            if Has_Error
              or else Current_Bound (Client)
                /= Base_Page + Rose.Words.Word (Pages)
            then
               return;
            end if;
            Have_Pages := Pages;
         end if;

         Address :=
           To_Address
             (Integer_Address (Base_Page) * Page_Size
              + Integer_Address (Start));
         Top := New_Top;
         Success := True;
      end;
   end Reserve;

end Restore.Heap;
