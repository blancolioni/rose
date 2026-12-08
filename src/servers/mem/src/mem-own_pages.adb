with System.Storage_Elements;

with Rose.Addresses;
with Rose.Limits;
with Rose.Words;

with Mem.Calls;
with Mem.Physical_Map;

package body Mem.Own_Pages is

   ------------
   -- Extend --
   ------------

   procedure Extend
     (Table   : in out Own_Table;
      Bytes   : Natural;
      Success : out Boolean)
   is
      use System.Storage_Elements;

      type Word_Page is
        array (1 .. Rose.Limits.Page_Size / 4) of Rose.Words.Word_32;

      Page : Rose.Addresses.Physical_Page_Address;
   begin
      Success := True;

      while Table.Mapped < Bytes loop
         Mem.Physical_Map.Allocate_Page (Page, Success);
         exit when not Success;

         declare
            Address : constant System.Address :=
                        Table.Base + Storage_Offset (Table.Mapped);
            Words   : Word_Page
              with Import, Address => Address;
         begin
            Mem.Calls.Load_Page (Page, Address);

            --  A loop, not an aggregate, which could be built on mem's
            --  one-page stack.

            for W of Words loop
               W := 0;
            end loop;
         end;

         Table.Mapped := Table.Mapped + Rose.Limits.Page_Size;
      end loop;
   end Extend;

end Mem.Own_Pages;
