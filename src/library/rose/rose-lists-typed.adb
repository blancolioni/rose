package body Rose.Lists.Typed is

   use System.Storage_Elements;
   use type Rose.Lists.Format.Unsigned.Unsigned_64;

   procedure Start (Item : in out Writer);
   --  Write the header, once.

   -------------
   -- Element --
   -------------

   function Element (Position : Cursor) return Element_Type is
      Bytes  : constant Storage_Array :=
        Rose.Lists.Format.Current (Position.Data);
      Last   : Storage_Offset := Bytes'First - 1;
      Result : Element_Type;
   begin
      Decode (Bytes, Last, Result);
      return Result;
   exception
      when Constraint_Error =>
         raise Format_Error with "record does not decode";
   end Element;

   -----------
   -- Flush --
   -----------

   procedure Flush (Item : in out Writer) is
   begin
      Start (Item);
      Rose.Lists.Format.Flush (Item.Data);
   end Flush;

   -----------------
   -- Has_Element --
   -----------------

   function Has_Element (Position : Cursor) return Boolean
   is (Position.Data.Present);

   ----------
   -- Next --
   ----------

   procedure Next (Position : in out Cursor) is
   begin
      Rose.Lists.Format.Next (Position.Data);
   end Next;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item  : in out Writer;
      Value : Element_Type)
   is
      Bytes : Storage_Array (1 .. Encoded_Length (Value));
      Last  : Storage_Offset := 0;
   begin
      Start (Item);
      Encode (Value, Bytes, Last);
      Rose.Lists.Format.Write (Item.Data, Bytes);
   end Put;

   -----------
   -- Start --
   -----------

   procedure Start (Position : in out Cursor) is
   begin
      if Position.Data.Started then
         return;
      end if;
      Rose.Lists.Format.Start (Position.Data, Keep_Table => False);

      --  The table isn't needed to decode a list of Element_Type, whose
      --  codec copes with fields added or missing, so it isn't kept.

      if Position.Data.Has_Header
        and then Position.Data.Type_Id
                   /= Rose.Lists.Format.Unsigned.Unsigned_64 (Type_Id)
      then
         raise Format_Error with "a list of another record";
      end if;
   end Start;

   -----------
   -- Start --
   -----------

   procedure Start (Item : in out Writer) is
   begin
      if not Item.Started then
         Item.Started := True;
         Rose.Lists.Format.Write
           (Item.Data,
            Rose.Lists.Format.Header
              (Rose.Lists.Format.Unsigned.Unsigned_64 (Type_Id), Fields));
      end if;
   end Start;

end Rose.Lists.Typed;
