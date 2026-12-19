with Ada.Streams;

package body Rose.Lists.Code_Points is

   use Ada.Streams;
   use type Rose.UTF_8.Decode_Result;

   procedure Advance (Position : in out Cursor);
   --  Decode the next code point, reading more of Source when the bytes
   --  read so far run out.

   procedure Send (Item : in out Writer);
   --  Send what Item holds, if anything.

   -------------
   -- Advance --
   -------------

   procedure Advance (Position : in out Cursor) is
      Code   : Rose.UTF_8.Code_Point;
      Result : Rose.UTF_8.Decode_Result;
   begin
      Position.Present := False;
      loop
         if Position.Next > Position.Last then
            if Position.Ended then
               if Rose.UTF_8.Pending (Position.Decoder) then
                  raise Format_Error with "text ends in a code point";
               end if;
               return;
            end if;

            declare
               Room : Stream_Element_Array
                 (1 .. Stream_Element_Offset (Position.Capacity));
               Got  : Stream_Element_Offset;
            begin
               Position.Source.Read (Room, Got);
               Position.Next := 1;
               Position.Last := 0;
               if Got < Room'First then
                  Position.Ended := True;
               else
                  for Element of Room (Room'First .. Got) loop
                     Position.Last := Position.Last + 1;
                     Position.Buffer (Position.Last) :=
                       Storage_Element (Element);
                  end loop;
               end if;
            end;

         else
            Rose.UTF_8.Decode
              (Position.Decoder,
               Character'Val (Position.Buffer (Position.Next)),
               Code, Result);
            Position.Next := Position.Next + 1;

            case Result is
               when Rose.UTF_8.Incomplete =>
                  null;
               when Rose.UTF_8.Decoded =>
                  Position.Current :=
                    Rose.Code_Points.To_Code_Point (Code);
                  Position.Present := True;
                  return;
               when Rose.UTF_8.Not_UTF_8 =>
                  raise Format_Error with "text is not UTF-8";
            end case;
         end if;
      end loop;
   end Advance;

   -------------
   -- Element --
   -------------

   function Element (Position : Cursor) return Code_Point
   is (Position.Current);

   -----------
   -- Flush --
   -----------

   procedure Flush (Item : in out Writer) is
   begin
      Send (Item);
   end Flush;

   -----------------
   -- Has_Element --
   -----------------

   function Has_Element (Position : Cursor) return Boolean
   is (Position.Present);

   ----------
   -- Next --
   ----------

   procedure Next (Position : in out Cursor) is
   begin
      Advance (Position);
   end Next;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item  : in out Writer;
      Value : Code_Point)
   is
      Bytes : constant String :=
        Rose.UTF_8.Encode (Rose.Code_Points.To_Code (Value));
   begin
      if Bytes'Length > Item.Buffer'Last - Item.Last then
         Send (Item);
      end if;

      if Bytes'Length > Item.Buffer'Length then

         --  A buffer too small for one code point: send it by itself.

         declare
            Data : Stream_Element_Array (1 .. Bytes'Length);
         begin
            for I in Bytes'Range loop
               Data (Stream_Element_Offset (I - Bytes'First + 1)) :=
                 Character'Pos (Bytes (I));
            end loop;
            Item.Target.Write (Data);
         end;
      else
         for Ch of Bytes loop
            Item.Last := Item.Last + 1;
            Item.Buffer (Item.Last) := Character'Pos (Ch);
         end loop;
      end if;
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item : in out Writer;
      Text : Wide_Wide_String)
   is
   begin
      for Ch of Text loop
         if not Rose.Code_Points.Is_Code_Point (Ch) then
            raise Constraint_Error with "not a code point";
         end if;
      end loop;

      for Ch of Text loop
         Put (Item, Ch);
      end loop;
   end Put;

   ----------
   -- Send --
   ----------

   procedure Send (Item : in out Writer) is
   begin
      if Item.Last > 0 then
         declare
            Data : Stream_Element_Array
              (1 .. Stream_Element_Offset (Item.Last));
         begin
            for I in Data'Range loop
               Data (I) :=
                 Stream_Element (Item.Buffer (Storage_Offset (I)));
            end loop;
            Item.Target.Write (Data);
         end;
         Item.Last := 0;
      end if;
   end Send;

   -----------
   -- Start --
   -----------

   procedure Start (Position : in out Cursor) is
   begin
      if not Position.Started then
         Position.Started := True;
         Advance (Position);
      end if;
   end Start;

end Rose.Lists.Code_Points;
