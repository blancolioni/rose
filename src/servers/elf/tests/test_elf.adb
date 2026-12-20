--  The tests of the elf server's reading of an image (#1763), built and
--  run on the host: "make test-elf" at the top.  Each pair of arguments
--  is an image and what the reader has to make of it, "load" or
--  "refuse"; run-tests.sh builds the images with the host's gcc.  The
--  checks are those of Elf.Loader before it adds a segment: a valid file
--  header of either class, program headers inside the image, segments
--  that Elf.Segments accepts, and an entry point in an executable one.

with Ada.Command_Line;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Formats.ELF;
with Rose.Words;

with Elf.Headers;
with Elf.Segments;

procedure Test_Elf is

   use System.Storage_Elements;
   use type Rose.Words.Word_64;

   Limit : constant Rose.Words.Word_64 := 16#E000_0000# - 16#0004_0000#;
   --  Elf.Loader's Stack_Base: the segments are below the stack.

   Failures : Natural := 0;

   function Loads (Path : String) return Boolean;
   --  True if Elf.Loader would load the image at Path: its machine is not
   --  checked, so that both classes can be tested here.

   -----------
   -- Loads --
   -----------

   function Loads (Path : String) return Boolean is
      type Image_Access is access Storage_Array;
      Size       : constant Storage_Count :=
        Storage_Count (Ada.Directories.Size (Path));
      Image      : constant Image_Access :=
        new Storage_Array (1 .. Storage_Count'Max (Size, 64));
      Image_Size : constant Rose.Words.Word_64 := Rose.Words.Word_64 (Size);
      File       : Ada.Streams.Stream_IO.File_Type;
      Info       : Elf.Headers.Header_Info;
      Valid      : Boolean;
   begin
      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Path);
      Storage_Array'Read
        (Ada.Streams.Stream_IO.Stream (File), Image (1 .. Size));
      Ada.Streams.Stream_IO.Close (File);

      if Size < Rose.Formats.ELF.Elf32_Header'Size / System.Storage_Unit
      then
         return False;
      end if;

      declare
         Header_32 : constant Rose.Formats.ELF.Elf32_Header
           with Import, Address => Image (1)'Address;
         Header_64 : constant Rose.Formats.ELF.Elf64_Header
           with Import, Address => Image (1)'Address;
      begin
         if Rose.Formats.ELF.Class_Of (Header_32.E_Ident)
           = Rose.Formats.ELF.ELFCLASS64
         then
            if Size
              < Rose.Formats.ELF.Elf64_Header'Size / System.Storage_Unit
            then
               return False;
            end if;
            Valid := Rose.Formats.ELF.Valid (Header_64);
            Info := Elf.Headers.To_Info (Header_64);
         else
            Valid := Rose.Formats.ELF.Valid (Header_32);
            Info := Elf.Headers.To_Info (Header_32);
         end if;
      end;

      if not Valid
        or else not Elf.Segments.Table_Fits (Info, Image_Size)
      then
         return False;
      end if;

      declare
         Entries : Elf.Segments.Entry_Array (1 .. Info.Table_Count);
         List    : Elf.Segments.Segment_List;
         Success : Boolean;
      begin
         for I in Entries'Range loop
            declare
               Offset : constant Storage_Offset :=
                 Storage_Offset (Info.Table_Offset)
                 + Storage_Offset ((I - 1) * Info.Entry_Size) + 1;
               PH_32  : constant Rose.Formats.ELF.Elf32_Program_Header
                 with Import, Address => Image (Offset)'Address;
               PH_64  : constant Rose.Formats.ELF.Elf64_Program_Header
                 with Import, Address => Image (Offset)'Address;
            begin
               Entries (I) :=
                 (if Info.Class = Rose.Formats.ELF.ELFCLASS64
                  then Elf.Headers.To_Entry (PH_64)
                  else Elf.Headers.To_Entry (PH_32));
            end;
         end loop;

         Elf.Segments.Describe (Entries, Image_Size, Limit, List, Success);
         return Success
           and then Elf.Segments.Contains (List, Info.Entry_Point);
      end;
   end Loads;

   Index : Positive := 1;

begin
   while Index < Ada.Command_Line.Argument_Count loop
      declare
         Path   : constant String := Ada.Command_Line.Argument (Index);
         Expect : constant Boolean :=
           Ada.Command_Line.Argument (Index + 1) = "load";
         Result : constant Boolean := Loads (Path);
         Name   : constant String := Ada.Directories.Simple_Name (Path);
         Said   : constant String :=
           (if Result then "loads" else "is refused");
      begin
         if Result = Expect then
            Ada.Text_IO.Put_Line ("PASS " & Name & " " & Said);
         else
            Ada.Text_IO.Put_Line ("FAIL " & Name & " " & Said);
            Failures := Failures + 1;
         end if;
      end;
      Index := Index + 2;
   end loop;

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Elf;
