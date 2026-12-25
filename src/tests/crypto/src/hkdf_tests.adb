with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.HKDF;

with Vector_Files;

procedure HKDF_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Rose.Crypto.HKDF;
   use Vector_Files;

   File    : Ada.Text_IO.File_Type;
   Checked : array (Hash_Algorithm) of Natural := (others => 0);
   Refused : Natural := 0;
   Wrong   : Natural := 0;

   procedure Check_Vector
     (Name : String;
      Hash : Hash_Algorithm;
      IKM  : Storage_Array;
      Salt : Storage_Array;
      Info : Storage_Array;
      OKM  : Storage_Array);

   procedure Fail (Name : String);

   ------------------
   -- Check_Vector --
   ------------------

   procedure Check_Vector
     (Name : String;
      Hash : Hash_Algorithm;
      IKM  : Storage_Array;
      Salt : Storage_Array;
      Info : Storage_Array;
      OKM  : Storage_Array)
   is
      Key    : Storage_Array (1 .. Hash_Length (Hash));
      Result : Storage_Array (1 .. OKM'Length);
   begin
      Extract (Hash, Salt, IKM, Key);
      Expand (Hash, Key, Info, Result);
      if Result /= OKM then
         Fail (Name);
      end if;

      --  Expand gives a prefix of the same output whatever the length,
      --  so asking for less gives the start of it, at any index.

      if OKM'Length > 1 then
         declare
            Half : Storage_Array (101 .. 100 + OKM'Length / 2);
         begin
            Expand (Hash, Key, Info, Half);
            if Half /= OKM (OKM'First .. OKM'First + Half'Length - 1) then
               Fail (Name & "-prefix");
            end if;
         end;
      end if;
   end Check_Vector;

   ----------
   -- Fail --
   ----------

   procedure Fail (Name : String) is
   begin
      Ada.Text_IO.Put_Line ("FAIL " & Name);
      Wrong := Wrong + 1;
   end Fail;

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
         elsif Text (1) /= "hkdf" or else Count /= 8 then
            raise Constraint_Error with "line: " & Line;
         else
            declare
               Hash : constant Hash_Algorithm :=
                        (if Text (2) = "sha256" then SHA_256
                         elsif Text (2) = "sha384" then SHA_384
                         else raise Constraint_Error
                           with "unknown hash: " & Text (2));
               Size : constant Storage_Count :=
                        Storage_Count'Value (Text (7));
            begin
               if Text (8) = "-" then
                  if Can_Expand (Hash, Size) then
                     Fail (Text (3) & ": too long, but allowed");
                  end if;
                  Refused := Refused + 1;
               else
                  Check_Vector
                    (Name => Text (3),
                     Hash => Hash,
                     IKM  => From_Hex (Text (4)),
                     Salt => From_Hex (Text (5)),
                     Info => From_Hex (Text (6)),
                     OKM  => From_Hex (Text (8)));
                  if From_Hex (Text (8))'Length /= Size then
                     raise Constraint_Error with "size: " & Line;
                  end if;
                  Checked (Hash) := Checked (Hash) + 1;
               end if;
            end;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   for Hash in Hash_Algorithm loop
      if Checked (Hash) = 0 then
         Fail ("hkdf: no " & Hash_Algorithm'Image (Hash)
               & " vectors in " & Path);
      end if;
   end loop;

   if Refused = 0 then
      Fail ("hkdf: no vectors that are too long in " & Path);
   end if;

   if Wrong = 0 then
      for Hash in Hash_Algorithm loop
         declare
            Image : constant String := Natural'Image (Checked (Hash));
         begin
            Ada.Text_IO.Put_Line
              ("PASS hkdf-" & (if Hash = SHA_256 then "sha256" else "sha384")
               & " (" & Image (Image'First + 1 .. Image'Last) & " vectors)");
         end;
      end loop;
      Ada.Text_IO.Put_Line ("PASS hkdf-too-long");
   end if;
   Failures := Failures + Wrong;
end HKDF_Tests;
