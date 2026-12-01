with Ada.Streams;

with Rose.Lists.Typed;

with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

package body Rose.Records.Direct is

   use Ada.Streams;
   use System.Storage_Elements;
   use type Rose.Objects.Endpoint_Id;

   subtype Sequence_Class is
     Rose.Interfaces.Records.Sequence.Sequence_Object'Class;

   package Lists is
     new Rose.Lists.Typed
       (Element_Type   => Element_Type,
        Type_Id        => Type_Id,
        Fields         => Fields,
        Encoded_Length => Encoded_Length,
        Encode         => Encode,
        Decode         => Decode);
   --  Only for the header of a list of Element_Type, which a version of
   --  an empty file is given.

   Row_Guess : constant := 256;
   --  The bytes asked for when a row is read. A longer row is read again,
   --  whole, once its first word has given its length.

   Header_Capacity : constant := 64;
   --  The writer's buffer for the header, which it sends by itself.

   function Encoding (Item : Element_Type) return Stream_Element_Array;
   --  Item's encoding, as a row.

   function Has_Record (Rows : in out Sequence_Class) return Boolean;
   --  True if Rows is a list of Element_Type, and False if it is an empty
   --  file, which has no record yet. Raises Type_Error if Rows is a list
   --  of another record, or isn't a list.

   procedure Read_Row
     (Rows : in out Sequence_Class;
      Row  : Positive_Count;
      Item : out Element_Type);
   --  Rows's row Row, decoded.

   procedure Write_Header (Version : in out Version_Type);
   --  Give Version the header of a list of Element_Type.

   ------------
   -- Append --
   ------------

   procedure Append
     (Version : in out Version_Type;
      Item    : Element_Type)
   is
   begin
      Version.Rows.Append_Row (Encoding (Item));
   end Append;

   -----------
   -- Close --
   -----------

   procedure Close (File : in out File_Type) is
   begin
      if File.Is_Open then
         File.Rows.Close;
         File.Is_Open := False;
      end if;
   end Close;

   -----------
   -- Close --
   -----------

   procedure Close (Version : in out Version_Type) is
   begin
      --  The client's Close releases the version, since a version is a
      --  Common.Resource, and then forgets its caps.

      if Version.Is_Open then
         Version.Is_Open := False;
         Version.Rows.Close;
      end if;
   end Close;

   ------------
   -- Commit --
   ------------

   procedure Commit (Version : in out Version_Type) is
   begin
      Version.Rows.Commit;
   end Commit;

   ------------
   -- Delete --
   ------------

   procedure Delete
     (Version : in out Version_Type;
      At_Row  : Positive_Count)
   is
   begin
      Version.Rows.Delete_Row (Positive (At_Row));
   end Delete;

   --------------
   -- Encoding --
   --------------

   function Encoding (Item : Element_Type) return Stream_Element_Array is
      Buffer : Storage_Array (1 .. Encoded_Length (Item));
      Last   : Storage_Offset := 0;
   begin
      Encode (Item, Buffer, Last);
      return Result : Stream_Element_Array (1 .. Stream_Element_Offset (Last))
      do
         for I in Result'Range loop
            Result (I) := Stream_Element (Buffer (Storage_Offset (I)));
         end loop;
      end return;
   end Encoding;

   ----------------
   -- Has_Record --
   ----------------

   function Has_Record (Rows : in out Sequence_Class) return Boolean is
      Found : Rose.Objects.Endpoint_Id;
   begin
      begin
         Found := Rows.Type_Id;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            raise Type_Error with "not a list of records";
      end;

      if Found = 0 then
         return False;
      elsif Found /= Type_Id then
         raise Type_Error with "a list of another record";
      else
         return True;
      end if;
   end Has_Record;

   ----------
   -- Open --
   ----------

   procedure Open
     (File     : in out File_Type;
      Sequence : in out Rose.Interfaces.Records.Sequence
        .Sequence_Object'Class)
   is
   begin
      Close (File);
      File.Rows.Open (Sequence.Sequence_Cap);
      File.Is_Open := True;
      declare
         Known : constant Boolean := Has_Record (File.Rows);
         pragma Unreferenced (Known);
      begin
         null;
      end;
   exception
      when Type_Error =>
         Close (File);
         raise;
   end Open;

   ----------
   -- Open --
   ----------

   procedure Open
     (Version : in out Version_Type;
      File    : in out Rose.Interfaces.Records.Writable_Sequence
        .Writable_Sequence_Object'Class)
   is
   begin
      Close (Version);
      declare
         New_Version : Rose.Interfaces.Files.Transactional_Writable_File
           .Transactional_Writable_File_Object'Class :=
             File.New_Version;
      begin
         Version.Rows.Open (New_Version.Transactional_Writable_File_Cap);
      end;
      Version.Is_Open := True;

      if not Has_Record (Version.Rows) then
         Write_Header (Version);
      end if;
   exception
      when Type_Error =>
         Close (Version);
         raise;
   end Open;

   ----------
   -- Read --
   ----------

   procedure Read
     (File : in out File_Type;
      Item : out Element_Type;
      From : Positive_Count)
   is
   begin
      Read_Row (File.Rows, From, Item);
   end Read;

   ----------
   -- Read --
   ----------

   procedure Read
     (Version : in out Version_Type;
      Item    : out Element_Type;
      From    : Positive_Count)
   is
   begin
      Read_Row (Version.Rows, From, Item);
   end Read;

   --------------
   -- Read_Row --
   --------------

   procedure Read_Row
     (Rows : in out Sequence_Class;
      Row  : Positive_Count;
      Item : out Element_Type)
   is

      procedure Decode_Row (Bytes : Stream_Element_Array);
      --  Decode Bytes, a row's whole encoding, into Item.

      function Length_Of
        (Bytes : Stream_Element_Array)
         return Stream_Element_Offset;
      --  The length of the record whose encoding starts Bytes: the low 24
      --  bits of its first word, which is little-endian.

      ----------------
      -- Decode_Row --
      ----------------

      procedure Decode_Row (Bytes : Stream_Element_Array) is
         Buffer : Storage_Array (1 .. Bytes'Length);
         Last   : Storage_Offset := 0;
      begin
         for I in Buffer'Range loop
            Buffer (I) :=
              Storage_Element
                (Bytes (Bytes'First + Stream_Element_Offset (I) - 1));
         end loop;
         Decode (Buffer, Last, Item);
      end Decode_Row;

      ---------------
      -- Length_Of --
      ---------------

      function Length_Of
        (Bytes : Stream_Element_Array)
         return Stream_Element_Offset
      is (Stream_Element_Offset (Bytes (Bytes'First))
          + 256 * Stream_Element_Offset (Bytes (Bytes'First + 1))
          + 65536 * Stream_Element_Offset (Bytes (Bytes'First + 2)));

      Guess  : Stream_Element_Array (1 .. Row_Guess);
      Last   : Stream_Element_Offset;
      Length : Stream_Element_Offset;
   begin
      Rows.Read_Row (Positive (Row), Guess, Last);
      if Last < 4 then
         raise Type_Error with "a row that isn't a record";
      end if;

      Length := Length_Of (Guess (1 .. 4));
      if Length <= Last then
         Decode_Row (Guess (1 .. Length));
      else
         declare
            Whole : Stream_Element_Array (1 .. Length);
         begin
            Rows.Read_Row (Positive (Row), Whole, Last);
            Decode_Row (Whole (1 .. Last));
         end;
      end if;
   end Read_Row;

   -------------
   -- Replace --
   -------------

   procedure Replace
     (Version : in out Version_Type;
      Item    : Element_Type;
      At_Row  : Positive_Count)
   is
   begin
      Version.Rows.Set_Row (Positive (At_Row), Encoding (Item));
   end Replace;

   --------------
   -- Rollback --
   --------------

   procedure Rollback (Version : in out Version_Type) is
   begin
      Version.Rows.Rollback;
   end Rollback;

   ----------
   -- Size --
   ----------

   function Size (File : in out File_Type) return Count is
   begin
      return Count (File.Rows.Row_Count);
   end Size;

   ----------
   -- Size --
   ----------

   function Size (Version : in out Version_Type) return Count is
   begin
      return Count (Version.Rows.Row_Count);
   end Size;

   ------------------
   -- Write_Header --
   ------------------

   procedure Write_Header (Version : in out Version_Type) is
      Stream : aliased Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
   begin
      declare
         Opened : Rose.Interfaces.Streams.Releasable_Writer
           .Releasable_Writer_Object'Class := Version.Rows.Rewrite;
      begin
         Stream.Open (Opened.Releasable_Writer_Cap);
      end;

      declare
         Output : Lists.Writer (Stream'Access, Header_Capacity);
      begin
         Output.Flush;
      end;

      --  Close releases the writer, which gives the version the header,
      --  and forgets its caps.

      Stream.Close;
   end Write_Header;

end Rose.Records.Direct;
