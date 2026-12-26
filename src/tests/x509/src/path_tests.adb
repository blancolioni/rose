with Ada.Directories;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.DER;
with Rose.X509.Paths;
with Rose.X509.PEM;

with Checks;
with Files;
with Vector_Files;

procedure Path_Tests (Directory : String) is

   use System.Storage_Elements;
   use Rose.X509.Paths;
   use type Rose.X509.PEM.Status;

   Before : constant Natural := Checks.Failures;
   Cases  : Natural := 0;

   function File_Of (Name : String) return String
   is (if Ada.Directories.Exists (Directory & "/paths/" & Name & ".pem")
       then Directory & "/paths/" & Name & ".pem"
       else Directory & "/certs/" & Name & ".pem");

   function Pem_Of (Names : String) return Storage_Array;
   --  The PEM text of the certificates Names, separated by commas, one
   --  after another; none if Names is "-".

   function Der_Of (Name : String) return Storage_Array;
   --  The bytes of the certificate Name.

   ------------
   -- Der_Of --
   ------------

   function Der_Of (Name : String) return Storage_Array is
      Text   : constant Storage_Array := Files.Read (File_Of (Name));
      Next   : Storage_Offset := Text'First;
      Into   : Storage_Array (1 .. 16_384);
      Last   : Storage_Offset;
      Result : Rose.X509.PEM.Status;
   begin
      Rose.X509.PEM.Next_Certificate (Text, Next, Into, Last, Result);
      if Result /= Rose.X509.PEM.Found then
         raise Constraint_Error with Name & ": " & Result'Image;
      end if;
      return Into (1 .. Last);
   end Der_Of;

   ------------
   -- Pem_Of --
   ------------

   function Pem_Of (Names : String) return Storage_Array is
      Comma : Natural := Names'First - 1;
   begin
      if Names = "-" then
         return (1 .. 0 => 0);
      end if;
      for I in Names'Range loop
         if Names (I) = ',' then
            Comma := I;
            exit;
         end if;
      end loop;
      if Comma < Names'First then
         return Files.Read (File_Of (Names));
      else
         return Files.Read (File_Of (Names (Names'First .. Comma - 1)))
           & Pem_Of (Names (Comma + 1 .. Names'Last));
      end if;
   end Pem_Of;

   File : Ada.Text_IO.File_Type;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Directory & "/paths.txt");

   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Vector_Files.Field_Array;
         Count  : Natural;

         function Field (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

      begin
         Vector_Files.Split (Line, Fields, Count);
         if Count /= 10 or else Field (1) /= "case" then
            Checks.Fail ("bad line in paths.txt: " & Line);
         else
            declare
               Name     : constant String := Field (2);
               Host     : constant String :=
                            (if Field (3) = "-" then "" else Field (3));
               Now      : constant Rose.DER.Seconds :=
                            Rose.DER.Seconds'Value (Field (4));
               Trusted  : constant Boolean := Field (5) = "1";
               Anchors  : constant Storage_Array := Pem_Of (Field (6));
               Chain    : constant String := Field (7);
               Expected : constant Outcome :=
                            (Failure'Value (Field (8)),
                             Natural'Value (Field (9)),
                             Field (10) = "1");
               Data     : Storage_Array (1 .. 65_536);
               Used     : Storage_Offset := 0;
               Slices_Of : Slices (1 .. Max_Chain + 2);
               Number   : Natural := 0;
               Start    : Positive := Chain'First;
               Result   : Outcome;
            begin
               if Chain /= "-" then
                  for I in Chain'First .. Chain'Last + 1 loop
                     if I > Chain'Last or else Chain (I) = ',' then
                        declare
                           Item      : constant String :=
                                         Chain (Start .. I - 1);
                           Truncated : constant Boolean :=
                                         Item'Length > 10
                                         and then Item (Item'First
                                                        .. Item'First + 9)
                                                  = "truncated:";
                           Bytes     : constant Storage_Array :=
                                         (if Truncated
                                          then Der_Of (Item (Item'First + 10
                                                             .. Item'Last))
                                          else Der_Of (Item));
                           Length    : constant Storage_Offset :=
                                         (if Truncated
                                          then Bytes'Length - 10
                                          else Bytes'Length);
                        begin
                           Number := Number + 1;
                           Data (Used + 1 .. Used + Length) :=
                             Bytes (Bytes'First .. Bytes'First + Length - 1);
                           Slices_Of (Number) := (Used + 1, Used + Length);
                           Used := Used + Length;
                        end;
                        Start := I + 1;
                     end if;
                  end loop;
               end if;

               Validate (Data (1 .. Used), Slices_Of (1 .. Number), Anchors,
                         Host, Now, Trusted, Result);
               Checks.Check
                 ("path " & Name & ": " & Result.Reason'Image
                  & Result.Position'Image & " "
                  & (if Result.By_Anchor then "by anchor" else "in chain")
                  & " for " & Expected.Reason'Image
                  & Expected.Position'Image,
                  Result = Expected);
               Cases := Cases + 1;
            end;
         end if;
      end;
   end loop;

   Ada.Text_IO.Close (File);
   Checks.Report ("paths", Before, Cases, "cases");
end Path_Tests;
