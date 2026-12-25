package body Test_Random_Feed is

   use System.Storage_Elements;

   Queue   : Storage_Array (1 .. 256);
   First   : Storage_Offset := 1;
   Last    : Storage_Offset := 0;
   Refused : Boolean := False;

   ----------
   -- Give --
   ----------

   procedure Give (Bytes : Storage_Array) is
      Count : constant Storage_Offset := Last - First + 1;
   begin
      Queue (1 .. Count) := Queue (First .. Last);
      Queue (Count + 1 .. Count + Bytes'Length) := Bytes;
      First := 1;
      Last := Count + Bytes'Length;
      Refused := False;
   end Give;

   ----------
   -- Read --
   ----------

   procedure Read
     (Item    : out Storage_Array;
      Success : out Boolean)
   is
   begin
      Item := (others => 0);
      Success := not Refused and then Last - First + 1 >= Item'Length;
      if Success then
         Item := Queue (First .. First + Item'Length - 1);
         First := First + Item'Length;
      end if;
   end Read;

   ------------
   -- Refuse --
   ------------

   procedure Refuse is
   begin
      Refused := True;
   end Refuse;

end Test_Random_Feed;
