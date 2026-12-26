with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.X25519;

with Vector_Files;

procedure X25519_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Rose.Crypto.X25519;
   use Vector_Files;

   File    : Ada.Text_IO.File_Type;
   Checked : Natural := 0;
   Refused : Natural := 0;
   Wrong   : Natural := 0;

   procedure Check
     (Name     : String;
      Result   : Point;
      Expected : String);

   procedure Check_Shared
     (Name        : String;
      Private_Key : Scalar;
      Peer        : Point;
      Expected    : Point);
   --  X25519 and Shared_Secret give Expected, and Shared_Secret refuses
   --  it if it is all zeros.

   procedure Fail (Name : String);

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Result   : Point;
      Expected : String)
   is
   begin
      if Result /= From_Hex (Expected) then
         Fail (Name);
      end if;
   end Check;

   ------------------
   -- Check_Shared --
   ------------------

   procedure Check_Shared
     (Name        : String;
      Private_Key : Scalar;
      Peer        : Point;
      Expected    : Point)
   is
      Secret : Point;
      Valid  : Boolean;
   begin
      if X25519 (Private_Key, Peer) /= Expected then
         Fail (Name);
      end if;
      Shared_Secret (Private_Key, Peer, Secret, Valid);
      if Secret /= Expected then
         Fail (Name & "-shared");
      end if;
      if Valid = (Expected = (Point'Range => 0)) then
         Fail (Name & "-valid");
      end if;
      if not Valid then
         Refused := Refused + 1;
      end if;
   end Check_Shared;

   ----------
   -- Fail --
   ----------

   procedure Fail (Name : String) is
   begin
      Ada.Text_IO.Put_Line ("FAIL " & Name);
      Wrong := Wrong + 1;
   end Fail;

begin

   --  RFC 7748, section 5.2.

   Check ("x25519-rfc7748-1",
          X25519
            (From_Hex ("a546e36bf0527c9d3b16154b82465edd"
                       & "62144c0ac1fc5a18506a2244ba449ac4"),
             From_Hex ("e6db6867583030db3594c1a424b15f7c"
                       & "726624ec26b3353b10a903a6d0ab1c4c")),
          "c3da55379de9c6908e94ea4df28d084f"
          & "32eccf03491c71f754b4075577a28552");
   Check ("x25519-rfc7748-2",
          X25519
            (From_Hex ("4b66e9d4d1b4673c5ad22691957d6af5"
                       & "c11b6421e0ea01d42ca4169e7918ba0d"),
             From_Hex ("e5210f12786811d3f4b7959d0538ae2c"
                       & "31dbe7106fc03c3efc4cd549c715a493")),
          "95cbde9476e8907d7aade45cb4b873f8"
          & "8b595a68799fa152e6f8f7647aac7957");

   declare
      K : Point := Base_Point;
      U : Point := Base_Point;
      T : Point;
   begin
      for Step in 1 .. 1_000 loop
         T := X25519 (K, U);
         U := K;
         K := T;
         if Step = 1 then
            Check ("x25519-rfc7748-iterated-1", K,
                   "422c8e7a6227d7bca1350b3e2bb7279f"
                   & "7897b87bb6854b783c60e80311ae3079");
         end if;
      end loop;
      Check ("x25519-rfc7748-iterated-1000", K,
             "684cf59ba83309552800ef566f2f4d3c"
             & "1c3887c49360e3875f2eb94d99532c51");
   end;

   --  RFC 7748, section 6.1.

   declare
      Alice : constant Scalar :=
                From_Hex ("77076d0a7318a57d3c16c17251b26645"
                          & "df4c2f87ebc0992ab177fba51db92c2a");
      Bob   : constant Scalar :=
                From_Hex ("5dab087e624a8a4b79e17f8b83800ee6"
                          & "6f3bb1292618b6fd1c2f8b27ff88e0eb");
      Shared : constant Point :=
                 From_Hex ("4a5d9d5ba4ce2de1728e3bf480350f25"
                           & "e07e21c947d19e3376f09b3c1e161742");
   begin
      Check ("x25519-rfc7748-alice", Public_Key (Alice),
             "8520f0098930a754748b7ddcb43ef75a"
             & "0dbf3a0d26381af4eba4a98eaa9b4e6a");
      Check ("x25519-rfc7748-bob", Public_Key (Bob),
             "de9edb7d7b7dc1b4d35b61c2ece43537"
             & "3f8343c85b78674dadfc7e146f882b4f");
      Check_Shared ("x25519-rfc7748-alice-bob", Alice, Public_Key (Bob),
                    Shared);
      Check_Shared ("x25519-rfc7748-bob-alice", Bob, Public_Key (Alice),
                    Shared);
   end;

   if Wrong = 0 then
      Ada.Text_IO.Put_Line ("PASS x25519-rfc7748");
   end if;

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
         elsif Text (1) /= "x25519" or else Count /= 5 then
            raise Constraint_Error with "line: " & Line;
         else
            Check_Shared
              (Name        => Text (2),
               Private_Key => From_Hex (Text (3)),
               Peer        => From_Hex (Text (4)),
               Expected    => From_Hex (Text (5)));
            Checked := Checked + 1;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   if Checked = 0 then
      Fail ("x25519: no vectors in " & Path);
   elsif Refused = 0 then
      Fail ("x25519: no all-zero secrets in " & Path);
   end if;

   if Wrong = 0 then
      declare
         Image   : constant String := Natural'Image (Checked);
         Refuses : constant String := Natural'Image (Refused);
      begin
         Ada.Text_IO.Put_Line
           ("PASS x25519-wycheproof ("
            & Image (Image'First + 1 .. Image'Last) & " vectors,"
            & Refuses & " all-zero secrets refused)");
      end;
   end if;
   Failures := Failures + Wrong;
end X25519_Tests;
