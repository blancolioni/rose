with Ada.Streams;

with Rose.Command_Line;
with Rose.Interfaces.Objects;

package body Rose.Lists.Format is

   use type Unsigned.Unsigned_64;

   function Field_Size
     (Wire  : Wire_Kind;
      Bytes : Storage_Array;
      Index : Storage_Offset)
      return Storage_Count;
   --  The length of a field of kind Wire whose encoding starts at Index.

   function Fill
     (Item  : in out Input;
      Count : Storage_Count)
      return Boolean;
   --  Read from Source until Count bytes are unread, or Source ends, and
   --  return True if they are. Count is at most Capacity.

   procedure Frame (Item : in out Input);
   --  Make the record at First the current record, if there is one.

   procedure Read_Into
     (Item   : in out Input;
      Buffer : in out Storage_Array);
   --  Fill all of Buffer from Source, without Item's buffer, which is
   --  empty. Raises Format_Error if Source ends first.

   procedure Send
     (Item : in out Output;
      Data : Storage_Array);
   --  Write Data to Target. Raises Command_Failed if Target refuses it.

   -------------
   -- Current --
   -------------

   function Current (Item : Input) return Storage_Array is
   begin
      if Item.Long then
         return To_Array (Item.Whole);
      else
         return Item.Buffer (Item.First .. Item.First + Item.Length - 1);
      end if;
   end Current;

   -----------------
   -- Field_Bytes --
   -----------------

   function Field_Bytes
     (Item  : Table;
      Field : Path;
      Bytes : Storage_Array)
      return Storage_Array
   is
      First, Last : Storage_Offset;
   begin
      Locate (Item, Field, Bytes, First, Last);
      return Bytes (First .. Last);
   end Field_Bytes;

   ----------------
   -- Field_Size --
   ----------------

   function Field_Size
     (Wire  : Wire_Kind;
      Bytes : Storage_Array;
      Index : Storage_Offset)
      return Storage_Count
   is
      Size : Storage_Count;
   begin
      if Index + 3 > Bytes'Last then
         raise Format_Error with "record cut short";
      end if;

      case Wire is
         when 1 | 3 | 5 | 6 =>
            Size := 4;
         when 2 | 4 =>
            Size := 8;
         when 7 =>
            Size := 4 + Padded (Storage_Count (Get_Word (Bytes, Index)));
         when 8 =>
            Size := Record_Length (Bytes, Index);
            if Size < 4 then
               raise Format_Error with "record shorter than its header";
            end if;
      end case;

      if Index + Size - 1 > Bytes'Last then
         raise Format_Error with "record cut short";
      end if;
      return Size;
   end Field_Size;

   ----------
   -- Fill --
   ----------

   function Fill
     (Item  : in out Input;
      Count : Storage_Count)
      return Boolean
   is
   begin
      if Item.Last - Item.First + 1 >= Count then
         return True;
      end if;

      --  Move what is unread to the start, to make room after it.

      if Item.First > 1 then
         declare
            Unread : constant Storage_Count := Item.Last - Item.First + 1;
         begin
            Item.Buffer (1 .. Unread) := Item.Buffer (Item.First .. Item.Last);
            Item.First := 1;
            Item.Last := Unread;
         end;
      end if;

      while not Item.Ended and then Item.Last < Count loop
         declare
            use Ada.Streams;
            Room : Stream_Element_Array
              (1 .. Stream_Element_Offset (Item.Capacity - Item.Last));
            Got  : Stream_Element_Offset;
         begin
            Item.Source.Read (Room, Got);
            if Got < Room'First then
               Item.Ended := True;
            else
               for Element of Room (Room'First .. Got) loop
                  Item.Last := Item.Last + 1;
                  Item.Buffer (Item.Last) := Storage_Element (Element);
               end loop;
            end if;
         end;
      end loop;

      return Item.Last - Item.First + 1 >= Count;
   end Fill;

   ----------
   -- Find --
   ----------

   function Find
     (Item   : Table;
      Name   : String;
      Result : out Path)
      return Boolean
   is
      Wanted : constant String := Key (Name);
      Start  : Positive := Wanted'First;
      First  : Positive := 1;
      Count  : Natural := Item.Top_Count;
   begin
      Result := (others => <>);
      for Index in Wanted'First .. Wanted'Last + 1 loop
         if Index > Wanted'Last or else Wanted (Index) = '.' then
            declare
               Part  : constant String := Wanted (Start .. Index - 1);
               Found : Natural := 0;
            begin
               if Result.Depth = Max_Depth then
                  return False;
               end if;

               for Field in First .. First + Count - 1 loop
                  if Ada.Strings.Unbounded.To_String
                       (Item.Fields (Field).Name) = Part
                  then
                     Found := Field;
                     exit;
                  end if;
               end loop;

               if Found = 0 then
                  return False;
               end if;

               Result.Depth := Result.Depth + 1;
               Result.Indices (Result.Depth) := Found;

               if Index <= Wanted'Last then
                  --  A dotted path goes on into a record.
                  if Item.Fields (Found).Wire /= 8 then
                     return False;
                  end if;
                  First := Item.Fields (Found).First_Child;
                  Count := Item.Fields (Found).Child_Count;
               end if;
               Start := Index + 1;
            end;
         end if;
      end loop;
      return Result.Depth > 0;
   end Find;

   -----------
   -- Flush --
   -----------

   procedure Flush (Item : in out Output) is
   begin
      if Item.Last > 0 then
         Send (Item, Item.Buffer (1 .. Item.Last));
         Item.Last := 0;
      end if;
   end Flush;

   -----------
   -- Frame --
   -----------

   procedure Frame (Item : in out Input) is
   begin
      Item.Long := False;
      Item.Whole.Clear;

      if not Fill (Item, 4) then
         if Item.First > Item.Last then
            Item.Present := False;
            return;
         end if;
         raise Format_Error with "record cut short";
      end if;

      Item.Length := Record_Length (Item.Buffer, Item.First);
      if Item.Length < 4 then
         raise Format_Error with "record shorter than its header";
      end if;

      if Item.Length <= Item.Capacity then
         if not Fill (Item, Item.Length) then
            raise Format_Error with "record cut short";
         end if;
      else
         --  A record longer than the buffer: what is buffered, and the
         --  rest straight from Source.

         declare
            Whole    : Storage_Array (1 .. Item.Length);
            Buffered : constant Storage_Count := Item.Last - Item.First + 1;
         begin
            Whole (1 .. Buffered) := Item.Buffer (Item.First .. Item.Last);
            Item.First := 1;
            Item.Last := 0;
            Read_Into (Item, Whole (Buffered + 1 .. Item.Length));
            Item.Whole := To_Vector (Whole);
            Item.Long := True;
         end;
      end if;

      Item.Present := True;
   end Frame;

   --------------
   -- Get_Word --
   --------------

   function Get_Word
     (Buffer : Storage_Array;
      Index  : Storage_Offset)
      return Unsigned.Unsigned_32
   is
      Result : Unsigned.Unsigned_32 := 0;
   begin
      for Offset in reverse Storage_Offset range 0 .. 3 loop
         Result := Unsigned.Shift_Left (Result, 8)
           or Unsigned.Unsigned_32 (Buffer (Index + Offset));
      end loop;
      return Result;
   end Get_Word;

   ------------
   -- Header --
   ------------

   function Header
     (Type_Id : Unsigned.Unsigned_64;
      Table   : Storage_Array)
      return Storage_Array
   is
      Result : Storage_Array (1 .. Header_Length + Table'Length);
      Last   : Storage_Offset := 0;
   begin
      Put_Word (Result, Last, Format_Word);
      Put_Word (Result, Last,
                Unsigned.Unsigned_32 (Type_Id and 16#FFFF_FFFF#));
      Put_Word (Result, Last,
                Unsigned.Unsigned_32 (Unsigned.Shift_Right (Type_Id, 32)));
      Put_Word (Result, Last, Unsigned.Unsigned_32 (Table'Length));
      Result (Last + 1 .. Result'Last) := Table;
      return Result;
   end Header;

   -----------------
   -- Join_Record --
   -----------------

   function Join_Record
     (Count  : Natural;
      Fields : Storage_Array)
      return Storage_Array
   is
      Result : Storage_Array (1 .. 4 + Fields'Length);
      Last   : Storage_Offset := 0;
   begin
      Put_Word (Result, Last,
                Unsigned.Unsigned_32 (Result'Length)
                or Unsigned.Shift_Left (Unsigned.Unsigned_32 (Count), 24));
      Result (5 .. Result'Last) := Fields;
      return Result;
   end Join_Record;

   ---------
   -- Key --
   ---------

   function Key (Name : String) return String is
      Result : String := Name;
   begin
      for Ch of Result loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         elsif Ch = '-' then
            Ch := '_';
         end if;
      end loop;
      return Result;
   end Key;

   ------------
   -- Locate --
   ------------

   procedure Locate
     (Item   : Table;
      Field  : Path;
      Bytes  : Storage_Array;
      First  : out Storage_Offset;
      Last   : out Storage_Offset)
   is
      Record_First : Storage_Offset := Bytes'First;
      Level_First  : Positive := 1;
   begin
      First := Bytes'First;
      Last := Bytes'First - 1;

      for Depth in 1 .. Field.Depth loop
         declare
            Flat     : constant Positive := Field.Indices (Depth);
            Position : constant Positive := Flat - Level_First + 1;
            Offset   : Storage_Offset := Record_First + 4;
         begin
            if Record_First + 3 > Bytes'Last
              or else Position > Record_Count (Bytes, Record_First)
            then
               raise Format_Error with "record has no field "
                 & Ada.Strings.Unbounded.To_String (Item.Fields (Flat).Name);
            end if;

            for Before in Level_First .. Flat - 1 loop
               Offset := Offset
                 + Field_Size (Item.Fields (Before).Wire, Bytes, Offset);
            end loop;

            if Depth = Field.Depth then
               First := Offset;
               Last := Offset
                 + Field_Size (Item.Fields (Flat).Wire, Bytes, Offset) - 1;
            else
               Record_First := Offset;
               Level_First := Item.Fields (Flat).First_Child;
            end if;
         end;
      end loop;
   end Locate;

   ----------
   -- Next --
   ----------

   procedure Next (Item : in out Input) is
   begin
      if not Item.Present then
         return;
      end if;
      if not Item.Long then
         Item.First := Item.First + Item.Length;
      end if;
      Frame (Item);
   end Next;

   -----------------
   -- Parse_Table --
   -----------------

   function Parse_Table (Bytes : Storage_Array) return Table is
      Result : Table;
      Last   : Storage_Offset := Bytes'First - 1;

      function Word return Unsigned.Unsigned_32;
      function Text return Ada.Strings.Unbounded.Unbounded_String;
      procedure Skip_Text;
      procedure Parse_Fields
        (Count : Natural;
         First : out Positive);

      ------------------
      -- Parse_Fields --
      ------------------

      procedure Parse_Fields
        (Count : Natural;
         First : out Positive)
      is
      begin
         First := Result.Fields.Last_Index + 1;
         for I in 1 .. Count loop
            Result.Fields.Append (Field_Description'(others => <>));
         end loop;

         for I in 0 .. Count - 1 loop
            declare
               Field : Field_Description;
               Kind  : Unsigned.Unsigned_32;
            begin
               Field.Name := Text;
               Skip_Text;
               --  The canonical form of its type.
               Kind := Word;
               if Kind not in 1 .. 8 then
                  raise Format_Error with "unknown field kind";
               end if;
               Field.Wire := Wire_Kind (Kind);

               case Field.Wire is
                  when 1 .. 4 =>

                     --  Its unit, prefixes and epoch (idle#118).

                     Field.Unit := Text;
                     declare
                        Prefixes : constant Unsigned.Unsigned_32 := Word;
                     begin
                        if Prefixes > 2 then
                           raise Format_Error with "unknown prefixes";
                        end if;
                        Field.Prefixes := Prefix_Kind'Val (Prefixes);
                     end;
                     Field.Epoch := Text;
                  when 6 =>
                     Field.Literal_Count := Natural (Word);
                     Field.First_Literal := Result.Literals.Last_Index + 1;
                     for L in 1 .. Field.Literal_Count loop
                        Result.Literals.Append (Text);
                     end loop;
                  when 8 =>
                     Field.Child_Count := Natural (Word);
                     Parse_Fields (Field.Child_Count, Field.First_Child);
                  when 5 | 7 =>
                     null;
               end case;

               Result.Fields.Replace_Element (First + I, Field);
            end;
         end loop;
      end Parse_Fields;

      ---------------
      -- Skip_Text --
      ---------------

      procedure Skip_Text is
         Skipped : constant Ada.Strings.Unbounded.Unbounded_String := Text;
         pragma Unreferenced (Skipped);
      begin
         null;
      end Skip_Text;

      ----------
      -- Text --
      ----------

      function Text return Ada.Strings.Unbounded.Unbounded_String is
         Length : constant Storage_Count := Storage_Count (Word);
         Result : String (1 .. Natural (Length));
      begin
         if Last + Padded (Length) > Bytes'Last then
            raise Format_Error with "field table cut short";
         end if;
         for I in Result'Range loop
            Result (I) :=
              Character'Val (Bytes (Last + Storage_Offset (I)));
         end loop;
         Last := Last + Padded (Length);
         return Ada.Strings.Unbounded.To_Unbounded_String (Result);
      end Text;

      ----------
      -- Word --
      ----------

      function Word return Unsigned.Unsigned_32 is
      begin
         if Last + 4 > Bytes'Last then
            raise Format_Error with "field table cut short";
         end if;
         Last := Last + 4;
         return Get_Word (Bytes, Last - 3);
      end Word;

      Top_First : Positive;
      pragma Warnings (Off, Top_First);
      --  Always 1: the record's own fields come first.

   begin
      if Bytes'Length = 0 then
         return Result;
      end if;
      Result.Top_Count := Natural (Word);
      Parse_Fields (Result.Top_Count, Top_First);
      return Result;
   end Parse_Table;

   --------------
   -- Put_Word --
   --------------

   procedure Put_Word
     (Buffer : in out Storage_Array;
      Last   : in out Storage_Offset;
      Value  : Unsigned.Unsigned_32)
   is
   begin
      for Shift in 0 .. 3 loop
         Last := Last + 1;
         Buffer (Last) :=
           Storage_Element
             (Unsigned.Shift_Right (Value, 8 * Shift) and 16#FF#);
      end loop;
   end Put_Word;

   ---------------
   -- Read_Into --
   ---------------

   procedure Read_Into
     (Item   : in out Input;
      Buffer : in out Storage_Array)
   is
      Last : Storage_Offset := Buffer'First - 1;
   begin
      while Last < Buffer'Last loop
         if Item.Ended then
            raise Format_Error with "record cut short";
         end if;

         declare
            use Ada.Streams;
            Room : Stream_Element_Array
              (1 .. Stream_Element_Offset (Buffer'Last - Last));
            Got  : Stream_Element_Offset;
         begin
            Item.Source.Read (Room, Got);
            if Got < Room'First then
               Item.Ended := True;
            else
               for Element of Room (Room'First .. Got) loop
                  Last := Last + 1;
                  Buffer (Last) := Storage_Element (Element);
               end loop;
            end if;
         end;
      end loop;
   end Read_Into;

   ----------
   -- Send --
   ----------

   procedure Send
     (Item : in out Output;
      Data : Storage_Array)
   is
      use Ada.Streams;
      Bytes : Stream_Element_Array (1 .. Stream_Element_Offset (Data'Length));
      Index : Stream_Element_Offset := 0;
   begin
      for Element of Data loop
         Index := Index + 1;
         Bytes (Index) := Stream_Element (Element);
      end loop;
      Item.Target.Write (Bytes);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>

         --  Target can refuse a write: a record file refuses records of
         --  another type, which petal can't check when it launches a
         --  command whose records it doesn't know, such as sort's
         --  (#2114). The writers here are a command's, so the command
         --  fails with a message rather than an unhandled exception.

         raise Rose.Command_Line.Command_Failed
           with "the output refused the list written to it";
   end Send;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item       : in out Input;
      Keep_Table : Boolean)
   is
      Table_Length : Storage_Count;
   begin
      if Item.Started then
         return;
      end if;
      Item.Started := True;

      if not Fill (Item, Header_Length) then
         if Item.First > Item.Last then
            --  An empty stream is an empty list.
            return;
         end if;
         raise Format_Error with "header cut short";
      end if;

      if Get_Word (Item.Buffer, Item.First) /= Format_Word then
         raise Format_Error with "not a list";
      end if;

      Item.Type_Id :=
        Unsigned.Unsigned_64 (Get_Word (Item.Buffer, Item.First + 4))
        or Unsigned.Shift_Left
             (Unsigned.Unsigned_64 (Get_Word (Item.Buffer, Item.First + 8)),
              32);
      Table_Length := Storage_Count (Get_Word (Item.Buffer, Item.First + 12));
      Item.First := Item.First + Header_Length;
      Item.Has_Header := True;

      while Table_Length > 0 loop
         declare
            Part : constant Storage_Count :=
              Storage_Count'Min (Table_Length, Item.Capacity);
         begin
            if not Fill (Item, Part) then
               raise Format_Error with "field table cut short";
            end if;
            if Keep_Table then
               for Index in Item.First .. Item.First + Part - 1 loop
                  Item.Table.Append (Item.Buffer (Index));
               end loop;
            end if;
            Item.First := Item.First + Part;
            Table_Length := Table_Length - Part;
         end;
      end loop;

      Frame (Item);
   end Start;

   --------------
   -- To_Array --
   --------------

   function To_Array (Item : Byte_Vectors.Vector) return Storage_Array is
      Result : Storage_Array (1 .. Storage_Offset (Item.Length));
      Index  : Storage_Offset := 0;
   begin
      for Element of Item loop
         Index := Index + 1;
         Result (Index) := Element;
      end loop;
      return Result;
   end To_Array;

   ---------------
   -- To_Vector --
   ---------------

   function To_Vector (Item : Storage_Array) return Byte_Vectors.Vector is
      Result : Byte_Vectors.Vector;
   begin
      for Element of Item loop
         Result.Append (Element);
      end loop;
      return Result;
   end To_Vector;

   -----------
   -- Write --
   -----------

   procedure Write
     (Item : in out Output;
      Data : Storage_Array)
   is
   begin
      if Data'Length > Item.Capacity - Item.Last then
         Flush (Item);
      end if;

      if Data'Length > Item.Capacity then
         Send (Item, Data);
      else
         Item.Buffer (Item.Last + 1 .. Item.Last + Data'Length) := Data;
         Item.Last := Item.Last + Data'Length;
      end if;
   end Write;

end Rose.Lists.Format;
