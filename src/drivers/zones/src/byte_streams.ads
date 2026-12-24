with Ada.Streams;

with DCF.Streams;

package Byte_Streams is

   use type DCF.Streams.Zs_Size_Type;

   --  Bytes in memory, read as a zip archive by Zip_Trees. Unlike
   --  DCF.Streams.Array_Zipstream, the index may be one past the last
   --  byte, where DCF puts it after reading an archive's last record.

   type Bytes_Access is access Ada.Streams.Stream_Element_Array;

   type Byte_Stream is new DCF.Streams.Root_Zipstream_Type with
      record
         Bytes : Bytes_Access;
         --  The bytes, from 1.
         Next  : DCF.Streams.Zs_Index_Type := 1;
      end record;

   overriding procedure Read
     (Stream : in out Byte_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Byte_Stream;
      Item   : Ada.Streams.Stream_Element_Array);
   --  Raises: the bytes are only read.

   overriding procedure Set_Index
     (S  : in out Byte_Stream;
      To : DCF.Streams.Zs_Index_Type);

   overriding function Index
     (S : Byte_Stream)
      return DCF.Streams.Zs_Index_Type
   is (S.Next);

   overriding function Size
     (S : Byte_Stream)
      return DCF.Streams.Zs_Size_Type
   is (DCF.Streams.Zs_Size_Type (S.Bytes'Length));

   overriding function End_Of_Stream (S : Byte_Stream) return Boolean
   is (S.Next > Size (S));

end Byte_Streams;
