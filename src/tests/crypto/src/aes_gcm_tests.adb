with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.AES_GCM;

with Vector_Files;

procedure AES_GCM_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Rose.Crypto.AES_GCM;
   use Vector_Files;

   File    : Ada.Text_IO.File_Type;
   Checked : array (Boolean) of Natural := (others => 0);
   --  The number of valid and of invalid vectors checked.
   Sizes   : array (Boolean) of Natural := (others => 0);
   --  The number checked with 256-bit keys, and with 128-bit ones.
   Wrong   : Natural := 0;

   procedure Check_Vector
     (Name   : String;
      Key    : Storage_Array;
      N      : Nonce;
      AAD    : Storage_Array;
      Plain  : Storage_Array;
      Cipher : Storage_Array;
      Tag    : Tag_Type;
      Valid  : Boolean);

   procedure Fail (Name : String);

   procedure Open_Any
     (Key   : Storage_Array;
      N     : Nonce;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean);

   procedure Seal_Any
     (Key  : Storage_Array;
      N    : Nonce;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type);
   --  Open or Seal with a 128-bit or a 256-bit key, by Key's length.

   ------------------
   -- Check_Vector --
   ------------------

   procedure Check_Vector
     (Name   : String;
      Key    : Storage_Array;
      N      : Nonce;
      AAD    : Storage_Array;
      Plain  : Storage_Array;
      Cipher : Storage_Array;
      Tag    : Tag_Type;
      Valid  : Boolean)
   is

      procedure Refused
        (Label : String;
         AAD   : Storage_Array;
         Data  : Storage_Array;
         Tag   : Tag_Type);
      --  Check that Data, AAD and Tag don't open, and that Data is left
      --  as it was.

      -------------
      -- Refused --
      -------------

      procedure Refused
        (Label : String;
         AAD   : Storage_Array;
         Data  : Storage_Array;
         Tag   : Tag_Type)
      is
         Copy   : Storage_Array := Data;
         Opened : Boolean;
      begin
         Open_Any (Key, N, AAD, Copy, Tag, Opened);
         if Opened then
            Fail (Name & "-" & Label & ": opened");
         elsif Copy /= Data then
            Fail (Name & "-" & Label & ": data changed");
         end if;
      end Refused;

   begin
      if not Valid then
         Refused ("invalid", AAD, Cipher, Tag);
         return;
      end if;

      declare
         Data   : Storage_Array := Plain;
         Result : Tag_Type;
      begin
         Seal_Any (Key, N, AAD, Data, Result);
         if Data /= Cipher or else Result /= Tag then
            Fail (Name & "-seal");
         end if;
      end;

      declare
         Data   : Storage_Array := Cipher;
         Opened : Boolean;
      begin
         Open_Any (Key, N, AAD, Data, Tag, Opened);
         if not Opened or else Data /= Plain then
            Fail (Name & "-open");
         end if;
      end;

      declare
         Changed : Tag_Type := Tag;
      begin
         Changed (Changed'Last) := Changed (Changed'Last) xor 16#80#;
         Refused ("tag", AAD, Cipher, Changed);
      end;

      if Cipher'Length > 0 then
         declare
            Changed : Storage_Array := Cipher;
         begin
            Changed (Changed'First) := Changed (Changed'First) xor 1;
            Refused ("ciphertext", AAD, Changed, Tag);
         end;
      end if;

      if AAD'Length > 0 then
         declare
            Changed : Storage_Array := AAD;
         begin
            Changed (Changed'Last) := Changed (Changed'Last) xor 1;
            Refused ("aad", Changed, Cipher, Tag);
         end;
      end if;
   end Check_Vector;

   ----------
   -- Fail --
   ----------

   procedure Fail (Name : String) is
   begin
      Ada.Text_IO.Put_Line ("FAIL aes-gcm " & Name);
      Wrong := Wrong + 1;
   end Fail;

   --------------
   -- Open_Any --
   --------------

   procedure Open_Any
     (Key   : Storage_Array;
      N     : Nonce;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
   begin
      if Key'Length = 16 then
         Open (Key_128 (Key), N, AAD, Data, Tag, Valid);
      else
         Open (Key_256 (Key), N, AAD, Data, Tag, Valid);
      end if;
   end Open_Any;

   --------------
   -- Seal_Any --
   --------------

   procedure Seal_Any
     (Key  : Storage_Array;
      N    : Nonce;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type)
   is
   begin
      if Key'Length = 16 then
         Seal (Key_128 (Key), N, AAD, Data, Tag);
      else
         Seal (Key_256 (Key), N, AAD, Data, Tag);
      end if;
   end Seal_Any;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Field_Array;
         Count  : Natural;

         function Text (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

      begin
         if Line'Length = 0 or else Line (Line'First) = '#' then
            Count := 0;
         else
            Split (Line, Fields, Count);
         end if;

         if Count = 0 then
            null;
         elsif Text (1) /= "aes_gcm" or else Count /= 9
           or else Text (9) not in "valid" | "invalid"
         then
            raise Constraint_Error with "line: " & Line;
         else
            declare
               Key    : constant Storage_Array := From_Hex (Text (3));
               Valid  : constant Boolean := Text (9) = "valid";
            begin
               if Key'Length not in 16 | 32 then
                  raise Constraint_Error with "key: " & Line;
               end if;
               Check_Vector
                 (Name   => Text (2),
                  Key    => Key,
                  N      => From_Hex (Text (4)),
                  AAD    => From_Hex (Text (5)),
                  Plain  => From_Hex (Text (6)),
                  Cipher => From_Hex (Text (7)),
                  Tag    => From_Hex (Text (8)),
                  Valid  => Valid);
               Checked (Valid) := Checked (Valid) + 1;
               Sizes (Key'Length = 32) := Sizes (Key'Length = 32) + 1;
            end;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   if Checked (True) = 0 or else Checked (False) = 0
     or else Sizes (True) = 0 or else Sizes (False) = 0
   then
      Fail ("vectors: too few kinds in " & Path);
   end if;

   if Wrong = 0 then
      declare
         Valid   : constant String := Natural'Image (Checked (True));
         Invalid : constant String := Natural'Image (Checked (False));
      begin
         Ada.Text_IO.Put_Line
           ("PASS aes-gcm (" & Valid (Valid'First + 1 .. Valid'Last)
            & " valid and " & Invalid (Invalid'First + 1 .. Invalid'Last)
            & " invalid vectors)");
      end;
   end if;
   Failures := Failures + Wrong;
end AES_GCM_Tests;
