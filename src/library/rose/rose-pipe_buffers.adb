package body Rose.Pipe_Buffers is

   use Ada.Streams;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Pipe_Buffer) is
   begin
      Item.Reader_Gone := True;
      Item.Held.Clear;
      Item.Head := 1;
   end Close;

   ----------------
   -- End_Stream --
   ----------------

   procedure End_Stream (Item : in out Pipe_Buffer) is
   begin
      Item.Writer_Gone := True;
   end End_Stream;

   ----------
   -- Fits --
   ----------

   function Fits
     (Item   : Pipe_Buffer;
      Length : Stream_Element_Offset)
      return Boolean
   is
   begin
      return Item.Used = 0
        or else Stream_Element_Offset (Item.Used) + Length <= Capacity;
   end Fits;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item  : in out Pipe_Buffer;
      Bytes : Stream_Element_Array)
   is
   begin
      for Byte of Bytes loop
         Item.Held.Append (Byte);
      end loop;
   end Put;

   -----------
   -- Reset --
   -----------

   procedure Reset (Item : in out Pipe_Buffer) is
   begin
      Item.Held.Clear;
      Item.Head := 1;
      Item.Writer_Gone := False;
      Item.Reader_Gone := False;
   end Reset;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item   : in out Pipe_Buffer;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Count : constant Natural :=
        Natural (Stream_Element_Offset'Min
                   (Buffer'Length, Stream_Element_Offset (Item.Used)));
   begin
      Buffer := (others => 0);
      for I in 1 .. Count loop
         Buffer (Buffer'First + Stream_Element_Offset (I - 1)) :=
           Item.Held (Item.Head + I - 1);
      end loop;
      Last := Buffer'First + Stream_Element_Offset (Count) - 1;
      Item.Head := Item.Head + Count;

      if Item.Used = 0 then
         Item.Held.Clear;
         Item.Head := 1;
      elsif Item.Head > Capacity / 2
        and then Item.Head > Natural (Item.Held.Length) / 2
      then
         Item.Held.Delete_First (Ada.Containers.Count_Type (Item.Head - 1));
         Item.Head := 1;
      end if;
   end Take;

end Rose.Pipe_Buffers;
