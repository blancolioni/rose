package body Byte_Streams is

   use type Ada.Streams.Stream_Element_Offset;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Byte_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      First : constant Ada.Streams.Stream_Element_Offset :=
        Ada.Streams.Stream_Element_Offset (Stream.Next);
      Count : Ada.Streams.Stream_Element_Offset;
   begin
      if Item'Length = 0 or else First > Stream.Bytes'Last then
         Last := Item'First - 1;
         return;
      end if;

      Count := Ada.Streams.Stream_Element_Offset'Min
        (Item'Length, Stream.Bytes'Last - First + 1);
      Item (Item'First .. Item'First + Count - 1) :=
        Stream.Bytes (First .. First + Count - 1);
      Last := Item'First + Count - 1;
      Stream.Next := Stream.Next + DCF.Streams.Zs_Size_Type (Count);
   end Read;

   ---------------
   -- Set_Index --
   ---------------

   overriding procedure Set_Index
     (S  : in out Byte_Stream;
      To : DCF.Streams.Zs_Index_Type)
   is
   begin
      S.Next := To;
   end Set_Index;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Stream : in out Byte_Stream;
      Item   : Ada.Streams.Stream_Element_Array)
   is
      pragma Unreferenced (Stream, Item);
   begin
      raise Constraint_Error with "the archive is only read";
   end Write;

end Byte_Streams;
