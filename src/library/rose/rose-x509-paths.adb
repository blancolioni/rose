with Rose.Crypto.ECDSA;
with Rose.Crypto.RSA;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;
with Rose.Crypto.SHA_512;

with Rose.X509.Names;
with Rose.X509.PEM;

package body Rose.X509.Paths is

   use type Rose.DER.Seconds;
   use type Rose.X509.PEM.Status;

   package Crypto_RSA renames Rose.Crypto.RSA;
   package ECDSA renames Rose.Crypto.ECDSA;

   type Certificate_Array is array (1 .. Max_Chain) of Certificate;
   type Used_Array is array (1 .. Max_Chain) of Boolean;

   type Search is
      record
         Best    : Outcome;
         Checked : Natural := 0;
      end record;
   --  What a search has found: the reason to give if no path is found,
   --  and how many signatures it has checked.

   function Rank (Reason : Failure) return Natural
   is (case Reason is
          when None           => 0,
          when Unknown_Issuer => 1,
          when Bad_Signature  => 2,
          when others         => 3);
   --  Which reason to give when the paths tried fail for different ones:
   --  one found on a certificate that a path reached and whose signature
   --  checked, before a bad signature, before no issuer at all.

   procedure Note
     (State     : in out Search;
      Reason    : Failure;
      Position  : Natural;
      By_Anchor : Boolean := False);
   --  Keep Reason as the one to give, if it ranks above the one kept.

   function Same_Bytes
     (Left_Data  : Storage_Array;
      Left       : Slice;
      Right_Data : Storage_Array;
      Right      : Slice)
      return Boolean;
   --  True if Left, of Left_Data, and Right, of Right_Data, are the same
   --  bytes.

   function Could_Issue
     (Child_Data  : Storage_Array;
      Child       : Certificate;
      Issuer_Data : Storage_Array;
      Issuer      : Certificate)
      return Boolean;
   --  True if Issuer's subject is Child's issuer, and their key
   --  identifiers agree if both have one.

   function Signature_Check
     (Child_Data  : Storage_Array;
      Child       : Certificate;
      Issuer_Data : Storage_Array;
      Issuer      : Certificate)
      return Failure;
   --  None if Child's signature verifies with Issuer's key.

   function Common_Check
     (Cert : Certificate;
      Now  : Rose.DER.Seconds)
      return Failure;
   --  What every certificate of a path must be: valid at Now, and without
   --  extensions that aren't understood or constraints that aren't
   --  applied.

   function CA_Check
     (Cert  : Certificate;
      Below : Natural)
      return Failure;
   --  What a certificate that signs another must be, with Below
   --  certificates under it before the server's.

   procedure Extend
     (Data     : Storage_Array;
      Chain    : Slices;
      Certs    : Certificate_Array;
      Used     : in out Used_Array;
      Anchors  : Storage_Array;
      Now      : Rose.DER.Seconds;
      Child    : Positive;
      Depth    : Positive;
      State    : in out Search;
      Into     : in out Storage_Array;
      Done     : out Boolean)
     with Pre => Into'First = 1 and then Into'Last = Max_Anchor_Length;
   --  Look for a path from the certificate Child of the chain, the Depth'th
   --  of the path so far, to an anchor. Done is True if one was found.
   --  Into is where each anchor is decoded. It is the caller's, and the
   --  same at every depth, so that the recursion keeps no buffer of its
   --  own on the stack in each frame (#2339): each depth is done with it
   --  before it goes deeper.

   --------------
   -- CA_Check --
   --------------

   function CA_Check
     (Cert  : Certificate;
      Below : Natural)
      return Failure
   is
   begin
      if not Cert.Has_Basic_Constraints
        or else not Cert.Is_CA
        or else (Cert.Has_Key_Usage
                 and then not Cert.Key_Usage (Key_Cert_Sign))
      then
         return Not_A_CA;
      elsif Cert.Has_Extended_Key_Usage
        and then not Cert.Server_Auth
        and then not Cert.Any_Extended_Key_Usage
      then
         return Not_For_Servers;
      elsif Cert.Has_Path_Length and then Below > Cert.Path_Length then
         return Path_Too_Long;
      else
         return None;
      end if;
   end CA_Check;

   ------------------
   -- Common_Check --
   ------------------

   function Common_Check
     (Cert : Certificate;
      Now  : Rose.DER.Seconds)
      return Failure
   is
   begin
      if Now < Cert.Not_Before then
         return Not_Yet_Valid;
      elsif Now > Cert.Not_After then
         return Expired;
      elsif Cert.Unknown_Critical then
         return Unknown_Critical;
      elsif Cert.Has_Unsupported_Constraint then
         return Unsupported_Constraint;
      else
         return None;
      end if;
   end Common_Check;

   -----------------
   -- Could_Issue --
   -----------------

   function Could_Issue
     (Child_Data  : Storage_Array;
      Child       : Certificate;
      Issuer_Data : Storage_Array;
      Issuer      : Certificate)
      return Boolean
   is
   begin
      return Same_Bytes (Child_Data, Child.Issuer, Issuer_Data, Issuer.Subject)
        and then
          (if Child.Has_Authority_Key_Id and then Issuer.Has_Subject_Key_Id
           then Same_Bytes (Child_Data, Child.Authority_Key_Id,
                            Issuer_Data, Issuer.Subject_Key_Id));
   end Could_Issue;

   ------------
   -- Extend --
   ------------

   procedure Extend
     (Data     : Storage_Array;
      Chain    : Slices;
      Certs    : Certificate_Array;
      Used     : in out Used_Array;
      Anchors  : Storage_Array;
      Now      : Rose.DER.Seconds;
      Child    : Positive;
      Depth    : Positive;
      State    : in out Search;
      Into     : in out Storage_Array;
      Done     : out Boolean)
   is
      Leaf      : constant Slice := Chain (Chain'First);
      Candidate : Boolean := False;
      Reason    : Failure;
   begin
      Done := False;

      --  The anchors, first.

      declare
         Next   : Storage_Offset := Anchors'First;
         Last   : Storage_Offset;
         Found  : Rose.X509.PEM.Status;
         Anchor : Certificate;
         Valid  : Status;
      begin
         loop
            Rose.X509.PEM.Next_Certificate (Anchors, Next, Into, Last, Found);
            exit when Found = Rose.X509.PEM.End_Of_Text;

            if Found = Rose.X509.PEM.Found then
               if Depth = 1
                 and then Same_Bytes (Data, Leaf, Into, (1, Last))
               then
                  --  The server's own certificate, pinned.

                  Done := True;
                  return;
               end if;

               Decode (Into (1 .. Last), Anchor, Valid);

               if Valid = Rose.X509.Valid
                 and then Could_Issue (Data, Certs (Child), Into, Anchor)
               then
                  Candidate := True;

                  --  The anchor would be the Depth + 1'th of the path,
                  --  which is never too long: a certificate sent is only
                  --  added below where an anchor still fits after it.

                  pragma Assert (Depth + 1 <= Max_Path);

                  if State.Checked >= Max_Signatures then
                     Note (State, Path_Too_Long, Child);
                     return;
                  end if;
                  State.Checked := State.Checked + 1;

                  Reason := Signature_Check (Data, Certs (Child),
                                             Into, Anchor);
                  if Reason /= None then
                     Note (State, Reason, Child);
                  else
                     Reason := Common_Check (Anchor, Now);
                     if Reason = None then
                        Reason := CA_Check (Anchor, Depth - 1);
                     end if;
                     if Reason = None then
                        Done := True;
                        return;
                     end if;
                     Note (State, Reason, 0, By_Anchor => True);
                  end if;
               end if;
            end if;
         end loop;
      end;

      --  Then the other certificates sent.

      for I in 1 .. Chain'Length loop
         if not Used (I)
           and then Could_Issue (Data, Certs (Child), Data, Certs (I))
         then
            Candidate := True;

            --  This certificate would be the Depth + 1'th of the path, and
            --  an anchor after it the Depth + 2'th.

            if Depth + 2 > Max_Path
              or else State.Checked >= Max_Signatures
            then
               Note (State, Path_Too_Long, I);
            else
               State.Checked := State.Checked + 1;
               Reason := Signature_Check (Data, Certs (Child),
                                          Data, Certs (I));
               if Reason /= None then
                  Note (State, Reason, Child);
               else
                  Reason := Common_Check (Certs (I), Now);
                  if Reason = None then
                     Reason := CA_Check (Certs (I), Depth - 1);
                  end if;
                  if Reason /= None then
                     Note (State, Reason, I);
                  else
                     Used (I) := True;
                     Extend (Data, Chain, Certs, Used, Anchors, Now,
                             I, Depth + 1, State, Into, Done);
                     Used (I) := False;
                     if Done then
                        return;
                     end if;
                  end if;
               end if;
            end if;
         end if;
      end loop;

      if not Candidate then
         Note (State, Unknown_Issuer, Child);
      end if;
   end Extend;

   ----------
   -- Note --
   ----------

   procedure Note
     (State     : in out Search;
      Reason    : Failure;
      Position  : Natural;
      By_Anchor : Boolean := False)
   is
   begin
      if Rank (Reason) > Rank (State.Best.Reason) then
         State.Best := (Reason, Position, By_Anchor);
      end if;
   end Note;

   ----------------
   -- Same_Bytes --
   ----------------

   function Same_Bytes
     (Left_Data  : Storage_Array;
      Left       : Slice;
      Right_Data : Storage_Array;
      Right      : Slice)
      return Boolean
   is
   begin
      if Is_Empty (Left) or else Is_Empty (Right) then
         return Is_Empty (Left) and then Is_Empty (Right);
      elsif Left.Last - Left.First /= Right.Last - Right.First then
         return False;
      else
         return Left_Data (Left.First .. Left.Last)
           = Right_Data (Right.First .. Right.Last);
      end if;
   end Same_Bytes;

   ---------------------
   -- Signature_Check --
   ---------------------

   function Signature_Check
     (Child_Data  : Storage_Array;
      Child       : Certificate;
      Issuer_Data : Storage_Array;
      Issuer      : Certificate)
      return Failure
   is
      Signed    : Storage_Array renames
                    Child_Data (Child.To_Be_Signed.First
                                .. Child.To_Be_Signed.Last);
      Signature : Storage_Array renames
                    Child_Data (Child.Signature.First
                                .. Child.Signature.Last);

      function Modulus return Storage_Array
      is (Issuer_Data (Issuer.Modulus.First .. Issuer.Modulus.Last));

      function Exponent return Storage_Array
      is (Issuer_Data (Issuer.Exponent.First .. Issuer.Exponent.Last));

      function Point return Storage_Array
      is (Issuer_Data (Issuer.Point.First .. Issuer.Point.Last));

      function Curve return ECDSA.Curve
      is (if Issuer.Public_Key = EC_P256 then ECDSA.P_256 else ECDSA.P_384);

      function Result (Verified : Boolean) return Failure
      is (if Verified then None else Bad_Signature);

   begin
      if Child.Algorithm = Unknown or else Issuer.Public_Key = Unknown then
         return Unsupported_Algorithm;
      end if;

      case Child.Algorithm is
         when Unknown =>
            return Unsupported_Algorithm;

         when RSA_PKCS1_SHA256 | RSA_PKCS1_SHA384 | RSA_PKCS1_SHA512
            | RSA_PSS_SHA256 | RSA_PSS_SHA384 | RSA_PSS_SHA512 =>
            if Issuer.Public_Key /= RSA then
               return Bad_Signature;
            end if;

            case Child.Algorithm is
               when RSA_PKCS1_SHA256 =>
                  return Result (Crypto_RSA.Verify_PKCS1
                    (Modulus, Exponent, Crypto_RSA.SHA_256,
                     Rose.Crypto.SHA_256.Hash (Signed), Signature));
               when RSA_PKCS1_SHA384 =>
                  return Result (Crypto_RSA.Verify_PKCS1
                    (Modulus, Exponent, Crypto_RSA.SHA_384,
                     Rose.Crypto.SHA_384.Hash (Signed), Signature));
               when RSA_PKCS1_SHA512 =>
                  return Result (Crypto_RSA.Verify_PKCS1
                    (Modulus, Exponent, Crypto_RSA.SHA_512,
                     Rose.Crypto.SHA_512.Hash (Signed), Signature));
               when RSA_PSS_SHA256 =>
                  return Result (Crypto_RSA.Verify_PSS
                    (Modulus, Exponent, Crypto_RSA.SHA_256,
                     Rose.Crypto.SHA_256.Hash (Signed), Signature));
               when RSA_PSS_SHA384 =>
                  return Result (Crypto_RSA.Verify_PSS
                    (Modulus, Exponent, Crypto_RSA.SHA_384,
                     Rose.Crypto.SHA_384.Hash (Signed), Signature));
               when others =>
                  return Result (Crypto_RSA.Verify_PSS
                    (Modulus, Exponent, Crypto_RSA.SHA_512,
                     Rose.Crypto.SHA_512.Hash (Signed), Signature));
            end case;

         when ECDSA_SHA256 | ECDSA_SHA384 =>
            if Issuer.Public_Key not in EC_P256 | EC_P384 then
               return Bad_Signature;
            elsif Child.Algorithm = ECDSA_SHA256 then
               return Result (ECDSA.Verify_DER
                 (Curve, Point, Rose.Crypto.SHA_256.Hash (Signed),
                  Signature));
            else
               return Result (ECDSA.Verify_DER
                 (Curve, Point, Rose.Crypto.SHA_384.Hash (Signed),
                  Signature));
            end if;
      end case;
   end Signature_Check;

   --------------
   -- Validate --
   --------------

   procedure Validate
     (Data    : Storage_Array;
      Chain   : Slices;
      Anchors : Storage_Array;
      Host    : String;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean;
      Result  : out Outcome)
   is
      Certs  : Certificate_Array;
      Used   : Used_Array := (others => False);
      State  : Search;
      Into   : Storage_Array (1 .. Max_Anchor_Length) := (others => 0);
      --  Where Extend decodes each anchor, at every depth (#2339).
      Done   : Boolean;
      Valid  : Status;
      Reason : Failure;
   begin
      Result := (others => <>);

      if not Trusted then
         Result.Reason := Untrusted_Clock;
         return;
      elsif Chain'Length = 0 then
         Result.Reason := Malformed;
         return;
      elsif Chain'Length > Max_Chain then
         Result := (Path_Too_Long, Max_Chain + 1, False);
         return;
      end if;

      for I in 1 .. Chain'Length loop
         declare
            Item : constant Slice := Chain (Chain'First + I - 1);
         begin
            if Is_Empty (Item)
              or else Item.First < Data'First
              or else Item.Last > Data'Last
            then
               Valid := Truncated;
            else
               Decode (Data (Item.First .. Item.Last), Certs (I), Valid);
            end if;
            if Valid /= Rose.X509.Valid then
               Result := (Malformed, I, False);
               return;
            end if;
         end;
      end loop;

      --  The server's certificate.

      declare
         Leaf : Certificate renames Certs (1);
      begin
         Reason := Common_Check (Leaf, Now);
         if Reason = None
           and then ((Leaf.Has_Key_Usage
                      and then not Leaf.Key_Usage (Digital_Signature))
                     or else (Leaf.Has_Extended_Key_Usage
                              and then not Leaf.Server_Auth
                              and then not Leaf.Any_Extended_Key_Usage))
         then
            Reason := Not_For_Servers;
         end if;
         if Reason = None
           and then not Rose.X509.Names.Matches_Host (Data, Leaf, Host)
         then
            Reason := Name_Mismatch;
         end if;
         if Reason /= None then
            Result := (Reason, 1, False);
            return;
         end if;
      end;

      Used (1) := True;
      Extend
        (Data, Chain, Certs, Used, Anchors, Now, 1, 1, State, Into, Done);

      if not Done then
         Result := State.Best;
         if Result.Reason = None then
            Result := (Unknown_Issuer, 1, False);
         end if;
      end if;
   end Validate;

end Rose.X509.Paths;
