with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with Interfaces;

with Rose.Capabilities;
with Rose.Configuration;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.System_Calls.Own_Bank;

with Tests.Files;
with Tests.Registry;

package body Tests.Configuration is

   use Ada.Streams;
   use type Interfaces.Integer_64;
   use type Interfaces.Unsigned_32;
   use type Rose.Capabilities.Capability;

   package Directory_Client renames
     Rose.Interfaces.Files.Writable_Directory.Client;

   subtype Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;

   Line_Feed : constant Character := Character'Val (10);

   Image_Length : constant := 10_000;
   --  Longer than a leaf's line, and than a page.

   Piece_Length : constant := 2_000;
   --  How much of the image is written at once.

   function Image_Byte (Index : Stream_Element_Offset) return Stream_Element
   is (Stream_Element (Index mod 251));

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its directories launched in Bank.

   procedure Write
     (Directory : in out Directory_Class;
      Name      : String;
      Text      : String);
   --  Make a file Name in Directory that holds Text.

   ------------------------
   -- Configuration_Test --
   ------------------------

   function Configuration_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      --  The directories are commands, which run in a bank that the test
      --  destroys to end them (#831).
      Passed    : Boolean;
   begin
      Ada.Text_IO.Put ("Configuration test");
      begin
         Passed := Run (Test_Bank.Bank_Cap);
      exception
         when others =>
            Test_Bank.Destroy;
            raise;
      end;
      Test_Bank.Destroy;
      return Passed;
   end Configuration_Test;

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": ");
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Defaults  : Directory_Client.Writable_Directory_Client;
      Overrides : Directory_Client.Writable_Directory_Client;
      Settings  : Rose.Configuration.Settings;

      function Children (Path : String) return String;
      --  The names that Iterate_Children gives for Path, each followed by
      --  a space, in the order it gives them.

      function Count_Of
        (Names : String;
         Name  : String)
         return Natural;
      --  How many times Name, followed by a space, is in Names.

      function Raises_Format_Error
        (Path     : String;
         Expected : String)
         return Boolean;
      --  Whether reading Path as a colour raises Format_Error with a
      --  message that starts with Expected.

      function Reads_Image return Boolean;
      --  Whether the image leaf reads back, through a reader, as written.

      --------------
      -- Children --
      --------------

      function Children (Path : String) return String is
         Result : String (1 .. 200);
         Last   : Natural := 0;

         procedure Add (Name : String);

         ---------
         -- Add --
         ---------

         procedure Add (Name : String) is
         begin
            Result (Last + 1 .. Last + Name'Length + 1) := Name & " ";
            Last := Last + Name'Length + 1;
         end Add;

      begin
         Rose.Configuration.Iterate_Children (Settings, Path, Add'Access);
         return Result (1 .. Last);
      end Children;

      --------------
      -- Count_Of --
      --------------

      function Count_Of
        (Names : String;
         Name  : String)
         return Natural
      is
         Word   : constant String := Name & " ";
         Result : Natural := 0;
         First  : Positive := Names'First;
      begin
         for Last in Names'Range loop
            if Names (Last) = ' ' then
               if Names (First .. Last) = Word then
                  Result := Result + 1;
               end if;
               First := Last + 1;
            end if;
         end loop;
         return Result;
      end Count_Of;

      -------------------------
      -- Raises_Format_Error --
      -------------------------

      function Raises_Format_Error
        (Path     : String;
         Expected : String)
         return Boolean
      is
      begin
         declare
            Value : constant Rose.Configuration.Colour :=
              Rose.Configuration.Get_Colour (Settings, Path, 0);
         begin
            return Fail (Path & " gave a colour:"
                         & Interfaces.Unsigned_32'Image (Value));
         end;
      exception
         when E : Rose.Configuration.Format_Error =>
            declare
               Message : constant String :=
                 Ada.Exceptions.Exception_Message (E);
            begin
               if Message'Length < Expected'Length
                 or else Message
                   (Message'First .. Message'First + Expected'Length - 1)
                   /= Expected
               then
                  return Fail ("wrong message for " & Path & ": "
                               & Message);
               end if;
               return True;
            end;
      end Raises_Format_Error;

      -----------------
      -- Reads_Image --
      -----------------

      function Reads_Image return Boolean is
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Buffer : Stream_Element_Array (1 .. Image_Length + 1);
         Count  : Stream_Element_Offset := 0;
         Last   : Stream_Element_Offset;
      begin
         Rose.Configuration.Open_Reader
           (Settings, "background/image", Reader);
         --  Each read goes into a buffer that starts at 1, as
         --  Rose.Configuration's do (idle#93).
         while Count < Buffer'Last loop
            declare
               Chunk : Stream_Element_Array (1 .. Buffer'Last - Count);
            begin
               Reader.Read (Chunk, Last);
               exit when Last < 1;
               Buffer (Count + 1 .. Count + Last) := Chunk (1 .. Last);
               Count := Count + Last;
            end;
         end loop;
         Rose.Interfaces.Streams.Releasable_Reader.Client.Close (Reader);

         if Count /= Image_Length then
            return Fail ("the image has"
                         & Natural'Image (Natural (Count)) & " bytes");
         end if;

         for I in 1 .. Count loop
            if Buffer (I) /= Image_Byte (I) then
               return Fail ("the image is wrong at"
                            & Natural'Image (Natural (I)));
            end if;
         end loop;

         return True;
      end Reads_Image;

   begin
      Defaults.Open (Tests.Registry.Launch_Directory (Bank));
      Overrides.Open (Tests.Registry.Launch_Directory (Bank));

      if Defaults.Writable_Directory_Cap = Rose.Capabilities.Null_Capability
        or else Overrides.Writable_Directory_Cap
          = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory server");
      end if;

      --  The defaults.

      declare
         Background : Directory_Class :=
           Defaults.Create_Directory ("background");
         Flags      : Directory_Class := Defaults.Create_Directory ("flags");
         Bad        : Directory_Class := Defaults.Create_Directory ("bad");
         Image      : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class :=
             Background.Create_File ("image");
         Data       : Stream_Element_Array (1 .. Image_Length);
      begin
         Write (Background, "colour", "#102030" & Line_Feed);
         Write (Background, "placement", "Tile" & Line_Feed);
         for I in Data'Range loop
            Data (I) := Image_Byte (I);
         end loop;
         --  In pieces, each of which fits in one invocation's buffer.
         for Piece in 0 .. Image_Length / Piece_Length - 1 loop
            Tests.Files.Append
              (Image,
               Data (Stream_Element_Offset (Piece * Piece_Length + 1)
                       .. Stream_Element_Offset
                            ((Piece + 1) * Piece_Length)));
         end loop;
         Write (Flags, "enabled", "true" & Line_Feed);
         Write (Bad, "colour", "red" & Line_Feed);
         Write (Defaults, "count", "42" & Line_Feed);
         Write (Defaults, "name", "rose");
         Write (Defaults, "lines", "a" & Line_Feed & "b" & Line_Feed);
      end;

      --  The overrides: a colour, a leaf of their own, and a branch where
      --  the defaults have a leaf.

      declare
         Background : Directory_Class :=
           Overrides.Create_Directory ("background");
         Count      : Directory_Class := Overrides.Create_Directory ("count");
         pragma Unreferenced (Count);
      begin
         Write (Background, "colour", "#ABCDEF" & Line_Feed);
         Write (Overrides, "extra", "x" & Line_Feed);
      end;

      if Rose.Configuration.Layer_Count (Settings) /= 0 then
         return Fail ("new settings have layers");
      end if;

      Rose.Configuration.Add_Layer (Settings, Overrides.Tree_Cap);
      Rose.Configuration.Add_Layer
        (Settings, Rose.Capabilities.Null_Capability);
      Rose.Configuration.Add_Layer (Settings, Defaults.Tree_Cap);

      if Rose.Configuration.Layer_Count (Settings) /= 2 then
         return Fail ("a null tree was added as a layer");
      end if;

      --  Values, from either layer.

      if Rose.Configuration.Get_Colour (Settings, "background/colour", 0)
        /= 16#AB_CD_EF#
      then
         return Fail ("the override's colour didn't win");
      end if;

      if Rose.Configuration.Get_Choice
        (Settings, "background/placement", "centre tile fill", 1) /= 2
      then
         return Fail ("the default's placement didn't show through");
      end if;

      if Rose.Configuration.Get_Integer (Settings, "count", 0) /= 42 then
         return Fail ("a branch hid the default's leaf");
      end if;

      if not Rose.Configuration.Get_Boolean (Settings, "flags/enabled", False)
      then
         return Fail ("wrong Boolean");
      end if;

      if Rose.Configuration.Get_String (Settings, "name") /= "rose" then
         return Fail ("wrong string, from a leaf with no line feed");
      end if;

      if Rose.Configuration.Get_String (Settings, "extra") /= "x" then
         return Fail ("wrong string from the overrides");
      end if;

      --  Missing leaves.

      if Rose.Configuration.Get_String (Settings, "missing", "default")
        /= "default"
        or else Rose.Configuration.Get_Integer (Settings, "missing/x", 7)
          /= 7
        or else Rose.Configuration.Get_Colour (Settings, "flags/colour", 5)
          /= 5
        or else Rose.Configuration.Get_Boolean
          (Settings, "name/enabled", True) /= True
      then
         return Fail ("a missing leaf didn't give its default");
      end if;

      if not Rose.Configuration.Has (Settings, "name")
        or else not Rose.Configuration.Has (Settings, "background/colour")
        or else Rose.Configuration.Has (Settings, "missing")
        or else Rose.Configuration.Has (Settings, "background")
      then
         return Fail ("wrong Has");
      end if;

      begin
         declare
            Value : constant String :=
              Rose.Configuration.Get_String (Settings, "missing");
         begin
            return Fail ("a missing leaf gave " & Value);
         end;
      exception
         when Rose.Configuration.Not_Found =>
            null;
      end;

      --  Bad leaves.

      if not Raises_Format_Error ("bad/colour", "bad/colour: ")
        or else not Raises_Format_Error ("lines", "lines: ")
        or else not Raises_Format_Error
          ("background/image", "background/image: ")
      then
         return False;
      end if;

      --  Children.

      declare
         Top        : constant String := Children ("");
         Background : constant String := Children ("background");
      begin
         if Top'Length /= 44
           or else Count_Of (Top, "background") /= 1
           or else Count_Of (Top, "count") /= 1
           or else Count_Of (Top, "extra") /= 1
           or else Count_Of (Top, "flags") /= 1
           or else Count_Of (Top, "bad") /= 1
           or else Count_Of (Top, "name") /= 1
           or else Count_Of (Top, "lines") /= 1
         then
            return Fail ("wrong children at the top: " & Top);
         end if;

         if Background'Length /= 23
           or else Count_Of (Background, "colour") /= 1
           or else Count_Of (Background, "placement") /= 1
           or else Count_Of (Background, "image") /= 1
         then
            return Fail ("wrong children of background: " & Background);
         end if;

         if Children ("missing") /= "" or else Children ("name") /= "" then
            return Fail ("a missing branch has children");
         end if;
      end;

      --  A large leaf, through a reader.

      if not Reads_Image then
         return False;
      end if;

      Rose.Configuration.Close (Settings);
      if Rose.Configuration.Layer_Count (Settings) /= 0 then
         return Fail ("closed settings have layers");
      end if;

      if Rose.Configuration.Get_String (Settings, "name", "none") /= "none"
      then
         return Fail ("closed settings have values");
      end if;

      Ada.Text_IO.Put
        (": the image is" & Natural'Image (Image_Length) & " bytes");
      return True;
   end Run;

   -----------
   -- Write --
   -----------

   procedure Write
     (Directory : in out Directory_Class;
      Name      : String;
      Text      : String)
   is
      File : Rose.Interfaces.Files.Writable_File
        .Writable_File_Object'Class := Directory.Create_File (Name);
      Data : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Data'Range loop
         Data (I) := Character'Pos (Text (Text'First + Natural (I) - 1));
      end loop;
      Tests.Files.Append (File, Data);
   end Write;

end Tests.Configuration;
