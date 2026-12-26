package body Rose.X509
  with SPARK_Mode
is

   use Rose.DER;

   --  The contents of the object identifiers that Decode knows.

   RSA_Encryption   : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#01#);
   RSA_PSS          : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#0A#);
   MGF1             : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#08#);
   RSA_SHA256       : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#0B#);
   RSA_SHA384       : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#0C#);
   RSA_SHA512       : constant Storage_Array (1 .. 9) :=
                        (16#2A#, 16#86#, 16#48#, 16#86#, 16#F7#, 16#0D#,
                         16#01#, 16#01#, 16#0D#);
   SHA256           : constant Storage_Array (1 .. 9) :=
                        (16#60#, 16#86#, 16#48#, 16#01#, 16#65#, 16#03#,
                         16#04#, 16#02#, 16#01#);
   SHA384           : constant Storage_Array (1 .. 9) :=
                        (16#60#, 16#86#, 16#48#, 16#01#, 16#65#, 16#03#,
                         16#04#, 16#02#, 16#02#);
   SHA512           : constant Storage_Array (1 .. 9) :=
                        (16#60#, 16#86#, 16#48#, 16#01#, 16#65#, 16#03#,
                         16#04#, 16#02#, 16#03#);
   EC_Public_Key    : constant Storage_Array (1 .. 7) :=
                        (16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#02#,
                         16#01#);
   P256             : constant Storage_Array (1 .. 8) :=
                        (16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#03#,
                         16#01#, 16#07#);
   P384             : constant Storage_Array (1 .. 5) :=
                        (16#2B#, 16#81#, 16#04#, 16#00#, 16#22#);
   ECDSA_With_256   : constant Storage_Array (1 .. 8) :=
                        (16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#04#,
                         16#03#, 16#02#);
   ECDSA_With_384   : constant Storage_Array (1 .. 8) :=
                        (16#2A#, 16#86#, 16#48#, 16#CE#, 16#3D#, 16#04#,
                         16#03#, 16#03#);
   Subject_Key_Ext  : constant Storage_Array (1 .. 3) :=
                        (16#55#, 16#1D#, 16#0E#);
   Key_Usage_Ext    : constant Storage_Array (1 .. 3) :=
                        (16#55#, 16#1D#, 16#0F#);
   Alt_Name_Ext     : constant Storage_Array (1 .. 3) :=
                        (16#55#, 16#1D#, 16#11#);
   Basic_Ext        : constant Storage_Array (1 .. 3) :=
                        (16#55#, 16#1D#, 16#13#);
   Authority_Key_Ext : constant Storage_Array (1 .. 3) :=
                         (16#55#, 16#1D#, 16#23#);
   Extended_Usage_Ext : constant Storage_Array (1 .. 3) :=
                          (16#55#, 16#1D#, 16#25#);
   Name_Constraints_Ext : constant Storage_Array (1 .. 3) :=
                            (16#55#, 16#1D#, 16#1E#);
   Policy_Mappings_Ext  : constant Storage_Array (1 .. 3) :=
                            (16#55#, 16#1D#, 16#21#);
   Policy_Constraints_Ext : constant Storage_Array (1 .. 3) :=
                              (16#55#, 16#1D#, 16#24#);
   Inhibit_Any_Policy_Ext : constant Storage_Array (1 .. 3) :=
                              (16#55#, 16#1D#, 16#36#);
   Server_Auth_Usage : constant Storage_Array (1 .. 8) :=
                         (16#2B#, 16#06#, 16#01#, 16#05#, 16#05#, 16#07#,
                          16#03#, 16#01#);
   Any_Usage         : constant Storage_Array (1 .. 4) :=
                         (16#55#, 16#1D#, 16#25#, 16#00#);

   type Hash_Kind is (Other_Hash, Hash_256, Hash_384, Hash_512);

   function Fits
     (Data  : Storage_Array;
      Outer : Element)
      return Boolean
   is (Is_Within (Data)
       and then Outer.First >= Data'First
       and then Outer.First <= Outer.Last + 1
       and then Outer.Last <= Data'Last);
   --  True if Outer's contents are in Data, so that they can be read.

   function To_Status (From : Rose.DER.Status) return Status
   is (case From is
          when Rose.DER.Valid       => Valid,
          when Rose.DER.Truncated   => Truncated,
          when Rose.DER.Not_DER     => Not_DER,
          when Rose.DER.Unsupported => Unsupported_Encoding,
          when Rose.DER.Wrong_Tag   => Bad_Structure);

   procedure Check_Name
     (Data   : Storage_Array;
      Name   : Element;
      Result : out Status)
     with Pre => Fits (Data, Name);
   --  Check that Name is a distinguished name: a sequence of sets, none
   --  empty, of attributes, each an object identifier and one value.

   procedure Read_Algorithm
     (Data      : Storage_Array;
      Algorithm : Element;
      Kind      : out Signature_Algorithm;
      Result    : out Status)
     with Pre => Fits (Data, Algorithm);
   --  The signature algorithm that the contents of the AlgorithmIdentifier
   --  Algorithm name.

   procedure Read_Hash
     (Data      : Storage_Array;
      Algorithm : Element;
      Hash      : out Hash_Kind;
      Result    : out Status)
     with Pre => Fits (Data, Algorithm);
   --  The hash that the contents of the AlgorithmIdentifier Algorithm
   --  name, with no parameters or NULL ones, as RSASSA-PSS names them.

   procedure Read_PSS
     (Data       : Storage_Array;
      Parameters : Element;
      Kind       : out Signature_Algorithm;
      Result     : out Status)
     with Pre => Fits (Data, Parameters);
   --  The algorithm that RSASSA-PSS-params Parameters give, or Unknown if
   --  they aren't the ones that RSA_PSS stands for.

   procedure Read_Key
     (Data   : Storage_Array;
      Info   : Element;
      Cert   : in out Certificate;
      Result : out Status)
     with Pre => Fits (Data, Info);
   --  The key in the SubjectPublicKeyInfo Info.

   procedure Read_Extensions
     (Data   : Storage_Array;
      Outer  : Element;
      Cert   : in out Certificate;
      Result : out Status)
     with Pre => Fits (Data, Outer);
   --  The extensions in (3) Outer.

   procedure Read_Extension
     (Data     : Storage_Array;
      Id       : Element;
      Value    : Element;
      Critical : Boolean;
      Cert     : in out Certificate;
      Result   : out Status)
     with Pre => Fits (Data, Id) and then Fits (Data, Value);
   --  The extension whose identifier is Id, from the contents of its
   --  OCTET STRING Value.

   procedure Read_TBS
     (Data      : Storage_Array;
      TBS       : Element;
      Cert      : in out Certificate;
      Algorithm : out Element;
      Result    : out Status)
     with Pre  => Fits (Data, TBS),
          Post => (if Result = Valid then Fits (Data, Algorithm));
   --  The fields of the tbsCertificate TBS, and its signature algorithm,
   --  to compare with the certificate's.

   function Same_Bytes
     (Data        : Storage_Array;
      Left, Right : Element)
      return Boolean
     with Pre => Fits (Data, Left) and then Fits (Data, Right);
   --  True if the whole of Left and of Right, tags and lengths included,
   --  are the same bytes.

   ----------------
   -- Check_Name --
   ----------------

   procedure Check_Name
     (Data   : Storage_Array;
      Name   : Element;
      Result : out Status)
   is
      Position : Storage_Offset := Name.First;
      Set      : Element;
      Inner    : Storage_Offset;
      Pair     : Element;
      Id       : Element;
      Value    : Element;
      R        : Rose.DER.Status;
   begin
      while Position <= Name.Last loop
         pragma Loop_Invariant
           (Position >= Name.First and then Position <= Name.Last + 1);

         Expect (Data, Position, Name.Last, Set_Tag, Set, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Set.Last < Set.First then
            Result := Bad_Name;
            return;
         end if;

         Inner := Set.First;
         while Inner <= Set.Last loop
            pragma Loop_Invariant
              (Inner >= Set.First and then Inner <= Set.Last + 1);

            Expect (Data, Inner, Set.Last, Sequence_Tag, Pair, R);
            if R = Rose.DER.Valid then
               Expect (Data, Pair.First, Pair.Last, Object_Id_Tag, Id, R);
            end if;
            if R = Rose.DER.Valid then
               Read (Data, Id.Last + 1, Pair.Last, Value, R);
            end if;
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif not Is_Valid_Object_Id (Data, Id) then
               Result := Not_DER;
               return;
            elsif Value.Last /= Pair.Last then
               Result := Bad_Name;
               return;
            end if;

            Inner := Pair.Last + 1;
         end loop;

         Position := Set.Last + 1;
      end loop;

      Result := Valid;
   end Check_Name;

   ------------
   -- Decode --
   ------------

   procedure Decode
     (Data   : Storage_Array;
      Cert   : out Certificate;
      Result : out Status)
   is
      Outer     : Element;
      TBS       : Element;
      Algorithm : Element;
      Inner     : Element;
      Signature : Element;
      R         : Rose.DER.Status;
   begin
      Cert := (others => <>);

      if Data'Length = 0 then
         Result := Truncated;
         return;
      end if;

      Expect (Data, Data'First, Data'Last, Sequence_Tag, Outer, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif Outer.Last /= Data'Last then
         Result := Trailing_Data;
         return;
      end if;

      Expect (Data, Outer.First, Outer.Last, Sequence_Tag, TBS, R);
      if R = Rose.DER.Valid then
         Expect (Data, TBS.Last + 1, Outer.Last, Sequence_Tag, Algorithm, R);
      end if;
      if R = Rose.DER.Valid then
         Expect (Data, Algorithm.Last + 1, Outer.Last, Bit_String_Tag,
                 Signature, R);
      end if;
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif Signature.Last /= Outer.Last then
         Result := Bad_Structure;
         return;
      elsif not Is_Valid_Bit_String (Data, Signature) then
         Result := Not_DER;
         return;
      elsif Unused_Bits (Data, Signature) /= 0
        or else Signature.Last = Signature.First
      then
         Result := Bad_Signature;
         return;
      end if;

      Cert.To_Be_Signed := (TBS.Start, TBS.Last);
      Cert.Signature := (Signature.First + 1, Signature.Last);

      Read_TBS (Data, TBS, Cert, Inner, Result);
      if Result /= Valid then
         return;
      end if;

      Read_Algorithm (Data, Algorithm, Cert.Algorithm, Result);
      if Result /= Valid then
         return;
      end if;

      if not Same_Bytes (Data, Algorithm, Inner) then
         Result := Algorithm_Mismatch;
      end if;
   end Decode;

   --------------------
   -- First_Alt_Name --
   --------------------

   function First_Alt_Name (Cert : Certificate) return Alt_Name_Cursor is
   begin
      return (Next => Cert.Alt_Names.First);
   end First_Alt_Name;

   -------------------
   -- Next_Alt_Name --
   -------------------

   procedure Next_Alt_Name
     (Data   : Storage_Array;
      Cert   : Certificate;
      Cursor : in out Alt_Name_Cursor;
      Kind   : out Alt_Name_Kind;
      Value  : out Slice;
      Found  : out Boolean)
   is
      Name : Element;
      R    : Rose.DER.Status;
   begin
      Kind := Other_Name;
      Value := (others => <>);
      Found := False;

      if not Cert.Has_Alt_Names
        or else Cert.Alt_Names.Last > Data'Last
        or else Cert.Alt_Names.First < Data'First
        or else Cursor.Next < Cert.Alt_Names.First
        or else Cursor.Next > Cert.Alt_Names.Last
      then
         return;
      end if;

      Read (Data, Cursor.Next, Cert.Alt_Names.Last, Name, R);
      if R /= Rose.DER.Valid then
         Cursor.Next := Cert.Alt_Names.Last + 1;
         return;
      end if;

      Cursor.Next := Name.Last + 1;
      Found := True;

      if Name.Kind = Context (2, False) then
         Kind := DNS_Name;
         Value := (Name.First, Name.Last);
      elsif Name.Kind = Context (7, False) then
         Kind := IP_Address;
         Value := (Name.First, Name.Last);
      end if;
   end Next_Alt_Name;

   --------------------
   -- Read_Algorithm --
   --------------------

   procedure Read_Algorithm
     (Data      : Storage_Array;
      Algorithm : Element;
      Kind      : out Signature_Algorithm;
      Result    : out Status)
   is
      Id         : Element;
      Parameters : Element;
      R          : Rose.DER.Status;
   begin
      Kind := Unknown;

      Expect (Data, Algorithm.First, Algorithm.Last, Object_Id_Tag, Id, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif not Is_Valid_Object_Id (Data, Id) then
         Result := Not_DER;
         return;
      end if;

      if Is_Object_Id (Data, Id, ECDSA_With_256)
        or else Is_Object_Id (Data, Id, ECDSA_With_384)
      then
         --  RFC 5758, 3.2: no parameters at all.

         if Id.Last /= Algorithm.Last then
            Result := Bad_Algorithm;
            return;
         end if;
         Kind := (if Is_Object_Id (Data, Id, ECDSA_With_256)
                  then ECDSA_SHA256 else ECDSA_SHA384);
         Result := Valid;
         return;
      end if;

      if Id.Last = Algorithm.Last then
         --  The others that Decode knows have parameters.

         Result := (if Is_Object_Id (Data, Id, RSA_SHA256)
                      or else Is_Object_Id (Data, Id, RSA_SHA384)
                      or else Is_Object_Id (Data, Id, RSA_SHA512)
                      or else Is_Object_Id (Data, Id, RSA_PSS)
                    then Bad_Algorithm else Valid);
         return;
      end if;

      Read (Data, Id.Last + 1, Algorithm.Last, Parameters, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif Parameters.Last /= Algorithm.Last then
         Result := Bad_Structure;
         return;
      end if;

      if Is_Object_Id (Data, Id, RSA_SHA256)
        or else Is_Object_Id (Data, Id, RSA_SHA384)
        or else Is_Object_Id (Data, Id, RSA_SHA512)
      then
         --  RFC 4055, 5: the parameters are NULL.

         if Parameters.Kind /= Null_Tag
           or else not Is_Valid_Null (Parameters)
         then
            Result := Bad_Algorithm;
            return;
         end if;
         Kind := (if Is_Object_Id (Data, Id, RSA_SHA256) then RSA_PKCS1_SHA256
                  elsif Is_Object_Id (Data, Id, RSA_SHA384)
                  then RSA_PKCS1_SHA384
                  else RSA_PKCS1_SHA512);
         Result := Valid;
      elsif Is_Object_Id (Data, Id, RSA_PSS) then
         if Parameters.Kind /= Sequence_Tag then
            Result := Bad_Algorithm;
            return;
         end if;
         Read_PSS (Data, Parameters, Kind, Result);
      else
         Result := Valid;
      end if;
   end Read_Algorithm;

   --------------------
   -- Read_Extension --
   --------------------

   procedure Read_Extension
     (Data     : Storage_Array;
      Id       : Element;
      Value    : Element;
      Critical : Boolean;
      Cert     : in out Certificate;
      Result   : out Status)
   is
      Item     : Element;
      Inner    : Element;
      Position : Storage_Offset;
      R        : Rose.DER.Status;
   begin
      if Is_Object_Id (Data, Id, Basic_Ext) then

         --  SEQUENCE { cA BOOLEAN DEFAULT FALSE,
         --             pathLenConstraint INTEGER (0 .. MAX) OPTIONAL }

         Expect (Data, Value.First, Value.Last, Sequence_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last then
            Result := Bad_Extension;
            return;
         end if;

         Cert.Has_Basic_Constraints := True;
         Position := Item.First;

         if Position <= Item.Last then
            Read (Data, Position, Item.Last, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            end if;

            if Inner.Kind = Boolean_Tag then
               if not Is_Valid_Boolean (Data, Inner)
                 or else not Boolean_Value (Data, Inner)
               then
                  --  FALSE is the default, which DER leaves out.

                  Result := Not_DER;
                  return;
               end if;
               Cert.Is_CA := True;
               Position := Inner.Last + 1;
            end if;
         end if;

         if Position <= Item.Last then
            Expect (Data, Position, Item.Last, Integer_Tag, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif not Is_Valid_Integer (Data, Inner) then
               Result := Not_DER;
               return;
            end if;

            Small_Integer (Data, Inner, Cert.Path_Length,
                           Cert.Has_Path_Length);
            if not Cert.Has_Path_Length or else Inner.Last /= Item.Last then
               Result := Bad_Extension;
               return;
            end if;
         end if;

      elsif Is_Object_Id (Data, Id, Key_Usage_Ext) then

         --  A named bit list: in DER, without trailing zero bits, so the
         --  last bit is set, and there are no more bits than names.

         Expect (Data, Value.First, Value.Last, Bit_String_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last then
            Result := Bad_Extension;
            return;
         elsif not Is_Valid_Bit_String (Data, Item) then
            Result := Not_DER;
            return;
         elsif Item.Last = Item.First then
            Result := Bad_Extension;
            return;
         elsif (Data (Item.Last) / 2 ** Unused_Bits (Data, Item)) mod 2 = 0
         then
            Result := Not_DER;
            return;
         elsif Item.Last - Item.First > 2
           or else (Item.Last - Item.First = 2
                    and then Unused_Bits (Data, Item) < 7)
         then
            Result := Bad_Extension;
            return;
         end if;

         Cert.Has_Key_Usage := True;
         for Bit in Key_Usage_Bit loop
            declare
               Index  : constant Natural := Key_Usage_Bit'Pos (Bit);
               Offset : constant Storage_Offset :=
                          Item.First + 1 + Storage_Offset (Index / 8);
            begin
               if Offset <= Item.Last then
                  Cert.Key_Usage (Bit) :=
                    (Data (Offset) / 2 ** (7 - Index mod 8)) mod 2 = 1;
               end if;
            end;
         end loop;

      elsif Is_Object_Id (Data, Id, Extended_Usage_Ext) then

         --  SEQUENCE SIZE (1 .. MAX) OF KeyPurposeId

         Expect (Data, Value.First, Value.Last, Sequence_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last or else Item.Last < Item.First then
            Result := Bad_Extension;
            return;
         end if;

         Cert.Has_Extended_Key_Usage := True;
         Position := Item.First;
         while Position <= Item.Last loop
            pragma Loop_Invariant
              (Position >= Item.First and then Position <= Item.Last + 1);

            Expect (Data, Position, Item.Last, Object_Id_Tag, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif not Is_Valid_Object_Id (Data, Inner) then
               Result := Not_DER;
               return;
            end if;

            if Is_Object_Id (Data, Inner, Server_Auth_Usage) then
               Cert.Server_Auth := True;
            elsif Is_Object_Id (Data, Inner, Any_Usage) then
               Cert.Any_Extended_Key_Usage := True;
            end if;

            Position := Inner.Last + 1;
         end loop;

      elsif Is_Object_Id (Data, Id, Alt_Name_Ext) then

         --  SEQUENCE SIZE (1 .. MAX) OF GeneralName, a choice told apart
         --  by its context tag, constructed for otherName, x400Address,
         --  directoryName and ediPartyName, and primitive for the rest.

         Expect (Data, Value.First, Value.Last, Sequence_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last or else Item.Last < Item.First then
            Result := Bad_Extension;
            return;
         end if;

         Position := Item.First;
         while Position <= Item.Last loop
            pragma Loop_Invariant
              (Position >= Item.First and then Position <= Item.Last + 1);

            Read (Data, Position, Item.Last, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif Inner.Kind.Class /= Context_Specific
              or else Inner.Kind.Number > 8
              or else Inner.Kind.Constructed
                        /= (Inner.Kind.Number in 0 | 3 | 4 | 5)
            then
               Result := Bad_Extension;
               return;
            end if;

            if Inner.Kind.Number = 2 then
               for I in Inner.First .. Inner.Last loop
                  if Data (I) >= 16#80# then
                     Result := Bad_Extension;
                     return;
                  end if;
               end loop;
            elsif Inner.Kind.Number = 7
              and then Length (Inner) /= 4
              and then Length (Inner) /= 16
            then
               Result := Bad_Extension;
               return;
            end if;

            Position := Inner.Last + 1;
         end loop;

         Cert.Has_Alt_Names := True;
         Cert.Alt_Names := (Item.First, Item.Last);

      elsif Is_Object_Id (Data, Id, Subject_Key_Ext) then

         Expect (Data, Value.First, Value.Last, Octet_String_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last then
            Result := Bad_Extension;
            return;
         end if;

         Cert.Has_Subject_Key_Id := True;
         Cert.Subject_Key_Id := (Item.First, Item.Last);

      elsif Is_Object_Id (Data, Id, Authority_Key_Ext) then

         --  SEQUENCE { keyIdentifier (0) OPTIONAL,
         --             authorityCertIssuer (1) OPTIONAL,
         --             authorityCertSerialNumber (2) OPTIONAL }

         Expect (Data, Value.First, Value.Last, Sequence_Tag, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Last /= Value.Last then
            Result := Bad_Extension;
            return;
         end if;

         declare
            Next_Tag : Tag_Number := 0;
         begin
            Position := Item.First;
            while Position <= Item.Last loop
               pragma Loop_Invariant
                 (Position >= Item.First and then Position <= Item.Last + 1);

               Read (Data, Position, Item.Last, Inner, R);
               if R /= Rose.DER.Valid then
                  Result := To_Status (R);
                  return;
               elsif Inner.Kind.Class /= Context_Specific
                 or else Inner.Kind.Number < Next_Tag
                 or else Inner.Kind.Number > 2
                 or else Inner.Kind.Constructed /= (Inner.Kind.Number = 1)
               then
                  Result := Bad_Extension;
                  return;
               end if;

               if Inner.Kind.Number = 0 then
                  Cert.Has_Authority_Key_Id := True;
                  Cert.Authority_Key_Id := (Inner.First, Inner.Last);
               end if;

               Next_Tag := Inner.Kind.Number + 1;
               Position := Inner.Last + 1;
            end loop;
         end;

      elsif Is_Object_Id (Data, Id, Name_Constraints_Ext)
        or else Is_Object_Id (Data, Id, Policy_Mappings_Ext)
        or else Is_Object_Id (Data, Id, Policy_Constraints_Ext)
        or else Is_Object_Id (Data, Id, Inhibit_Any_Policy_Ext)
      then
         Cert.Has_Unsupported_Constraint := True;

      elsif Critical then
         Cert.Unknown_Critical := True;
      end if;

      Result := Valid;
   end Read_Extension;

   ---------------------
   -- Read_Extensions --
   ---------------------

   procedure Read_Extensions
     (Data   : Storage_Array;
      Outer  : Element;
      Cert   : in out Certificate;
      Result : out Status)
   is
      List     : Element;
      Position : Storage_Offset;
      Item     : Element;
      Id       : Element;
      Value    : Element;
      Critical : Boolean;
      R        : Rose.DER.Status;
   begin
      Expect (Data, Outer.First, Outer.Last, Sequence_Tag, List, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif List.Last /= Outer.Last then
         Result := Bad_Structure;
         return;
      elsif List.Last < List.First then
         Result := Bad_Extension;
         return;
      end if;

      Position := List.First;
      while Position <= List.Last loop
         pragma Loop_Invariant
           (Position >= List.First and then Position <= List.Last + 1);

         --  Extension ::= SEQUENCE { extnID OBJECT IDENTIFIER,
         --    critical BOOLEAN DEFAULT FALSE, extnValue OCTET STRING }

         Expect (Data, Position, List.Last, Sequence_Tag, Item, R);
         if R = Rose.DER.Valid then
            Expect (Data, Item.First, Item.Last, Object_Id_Tag, Id, R);
         end if;
         if R = Rose.DER.Valid then
            Read (Data, Id.Last + 1, Item.Last, Value, R);
         end if;
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif not Is_Valid_Object_Id (Data, Id) then
            Result := Not_DER;
            return;
         end if;

         Critical := False;
         if Value.Kind = Boolean_Tag then
            if not Is_Valid_Boolean (Data, Value)
              or else not Boolean_Value (Data, Value)
            then
               Result := Not_DER;
               return;
            end if;
            Critical := True;
            Read (Data, Value.Last + 1, Item.Last, Value, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            end if;
         end if;

         if Value.Kind /= Octet_String_Tag or else Value.Last /= Item.Last
         then
            Result := Bad_Structure;
            return;
         end if;

         --  Each extension at most once (RFC 5280, 4.2): compare this one
         --  with the identifiers of those before it.

         declare
            Earlier : Storage_Offset := List.First;
            Other   : Element;
            Other_Id : Element;
         begin
            while Earlier < Item.Start loop
               pragma Loop_Invariant
                 (Earlier >= List.First and then Earlier <= Item.Start);

               Expect (Data, Earlier, Item.Start - 1, Sequence_Tag, Other, R);
               if R = Rose.DER.Valid then
                  Expect (Data, Other.First, Other.Last, Object_Id_Tag,
                          Other_Id, R);
               end if;
               if R /= Rose.DER.Valid then
                  Result := To_Status (R);
                  return;
               elsif Length (Other_Id) = Length (Id)
                 and then Same_Bytes (Data, Other_Id, Id)
               then
                  Result := Duplicate_Extension;
                  return;
               end if;
               Earlier := Other.Last + 1;
            end loop;
         end;

         Read_Extension (Data, Id, Value, Critical, Cert, Result);
         if Result /= Valid then
            return;
         end if;

         Position := Item.Last + 1;
      end loop;

      Result := Valid;
   end Read_Extensions;

   ---------------
   -- Read_Hash --
   ---------------

   procedure Read_Hash
     (Data      : Storage_Array;
      Algorithm : Element;
      Hash      : out Hash_Kind;
      Result    : out Status)
   is
      Id         : Element;
      Parameters : Element;
      R          : Rose.DER.Status;
   begin
      Hash := Other_Hash;

      Expect (Data, Algorithm.First, Algorithm.Last, Object_Id_Tag, Id, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif not Is_Valid_Object_Id (Data, Id) then
         Result := Not_DER;
         return;
      end if;

      if Id.Last /= Algorithm.Last then
         Read (Data, Id.Last + 1, Algorithm.Last, Parameters, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Parameters.Last /= Algorithm.Last
           or else Parameters.Kind /= Null_Tag
           or else not Is_Valid_Null (Parameters)
         then
            Result := Bad_Algorithm;
            return;
         end if;
      end if;

      Hash := (if Is_Object_Id (Data, Id, SHA256) then Hash_256
               elsif Is_Object_Id (Data, Id, SHA384) then Hash_384
               elsif Is_Object_Id (Data, Id, SHA512) then Hash_512
               else Other_Hash);
      Result := Valid;
   end Read_Hash;

   --------------
   -- Read_Key --
   --------------

   procedure Read_Key
     (Data   : Storage_Array;
      Info   : Element;
      Cert   : in out Certificate;
      Result : out Status)
   is
      Algorithm  : Element;
      Id         : Element;
      Parameters : Element;
      Key        : Element;
      Sequence   : Element;
      Modulus    : Element;
      Exponent   : Element;
      R          : Rose.DER.Status;
   begin
      Expect (Data, Info.First, Info.Last, Sequence_Tag, Algorithm, R);
      if R = Rose.DER.Valid then
         Expect (Data, Algorithm.First, Algorithm.Last, Object_Id_Tag, Id, R);
      end if;
      if R = Rose.DER.Valid then
         Expect (Data, Algorithm.Last + 1, Info.Last, Bit_String_Tag, Key, R);
      end if;
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif Key.Last /= Info.Last then
         Result := Bad_Structure;
         return;
      elsif not Is_Valid_Object_Id (Data, Id)
        or else not Is_Valid_Bit_String (Data, Key)
      then
         Result := Not_DER;
         return;
      end if;

      Cert.Public_Key_Info := (Info.Start, Info.Last);

      if Is_Object_Id (Data, Id, RSA_Encryption) then

         --  NULL parameters, and the key RSAPublicKey ::=
         --  SEQUENCE { modulus INTEGER, publicExponent INTEGER } (RFC 8017).

         Read (Data, Id.Last + 1, Algorithm.Last, Parameters, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Parameters.Last /= Algorithm.Last
           or else Parameters.Kind /= Null_Tag
           or else not Is_Valid_Null (Parameters)
           or else Unused_Bits (Data, Key) /= 0
         then
            Result := Bad_Key;
            return;
         end if;

         Expect (Data, Key.First + 1, Key.Last, Sequence_Tag, Sequence, R);
         if R = Rose.DER.Valid then
            Expect (Data, Sequence.First, Sequence.Last, Integer_Tag,
                    Modulus, R);
         end if;
         if R = Rose.DER.Valid then
            Expect (Data, Modulus.Last + 1, Sequence.Last, Integer_Tag,
                    Exponent, R);
         end if;
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Sequence.Last /= Key.Last
           or else Exponent.Last /= Sequence.Last
         then
            Result := Bad_Key;
            return;
         elsif not Is_Valid_Integer (Data, Modulus)
           or else not Is_Valid_Integer (Data, Exponent)
         then
            Result := Not_DER;
            return;
         elsif not Is_Positive_Integer (Data, Modulus)
           or else not Is_Positive_Integer (Data, Exponent)
         then
            Result := Bad_Key;
            return;
         end if;

         Cert.Public_Key := RSA;
         Cert.Modulus := (Modulus.First, Modulus.Last);
         Cert.Exponent := (Exponent.First, Exponent.Last);

      elsif Is_Object_Id (Data, Id, EC_Public_Key) then

         --  A named curve, and an uncompressed point (RFC 5480).

         Expect (Data, Id.Last + 1, Algorithm.Last, Object_Id_Tag,
                 Parameters, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Parameters.Last /= Algorithm.Last then
            Result := Bad_Key;
            return;
         elsif not Is_Valid_Object_Id (Data, Parameters) then
            Result := Not_DER;
            return;
         end if;

         declare
            Kind   : constant Key_Kind :=
                       (if Is_Object_Id (Data, Parameters, P256)
                        then EC_P256
                        elsif Is_Object_Id (Data, Parameters, P384)
                        then EC_P384
                        else Unknown);
            Length : constant Storage_Count :=
                       (case Kind is
                           when EC_P256 => 65,
                           when EC_P384 => 97,
                           when others  => 0);
         begin
            if Kind /= Unknown then
               if Unused_Bits (Data, Key) /= 0
                 or else Key.Last - Key.First /= Length
                 or else Data (Key.First + 1) /= 16#04#
               then
                  Result := Bad_Key;
                  return;
               end if;

               Cert.Public_Key := Kind;
               Cert.Point := (Key.First + 1, Key.Last);
            end if;
         end;
      end if;

      Result := Valid;
   end Read_Key;

   --------------
   -- Read_PSS --
   --------------

   procedure Read_PSS
     (Data       : Storage_Array;
      Parameters : Element;
      Kind       : out Signature_Algorithm;
      Result     : out Status)
   is
      --  RSASSA-PSS-params ::= SEQUENCE {
      --    hashAlgorithm    (0) HashAlgorithm DEFAULT sha1,
      --    maskGenAlgorithm (1) MaskGenAlgorithm DEFAULT mgf1SHA1,
      --    saltLength       (2) INTEGER DEFAULT 20,
      --    trailerField     (3) TrailerField DEFAULT trailerFieldBC }
      --  (RFC 4055, 3.1). Only sha1 is left to default when the hash is
      --  one of those RSA_PSS stands for, and the trailer is always the
      --  default, so a certificate that Decode knows has (0), (1) and (2),
      --  and no (3).

      Position : Storage_Offset := Parameters.First;
      Field    : Element;
      Inner    : Element;
      Id       : Element;
      Hash     : Hash_Kind := Other_Hash;
      Mask     : Hash_Kind := Other_Hash;
      Salt     : Natural := 20;
      Valid_Salt : Boolean;
      Next_Tag : Tag_Number := 0;
      R        : Rose.DER.Status;
   begin
      Kind := Unknown;

      while Position <= Parameters.Last loop
         pragma Loop_Invariant
           (Position >= Parameters.First
              and then Position <= Parameters.Last + 1);

         Read (Data, Position, Parameters.Last, Field, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Field.Kind.Class /= Context_Specific
           or else not Field.Kind.Constructed
           or else Field.Kind.Number < Next_Tag
           or else Field.Kind.Number > 3
         then
            Result := Bad_Algorithm;
            return;
         end if;

         if Field.Kind.Number = 0 then
            Expect (Data, Field.First, Field.Last, Sequence_Tag, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif Inner.Last /= Field.Last then
               Result := Bad_Algorithm;
               return;
            end if;
            Read_Hash (Data, Inner, Hash, Result);
            if Result /= Valid then
               return;
            end if;

         elsif Field.Kind.Number = 1 then
            --  MaskGenAlgorithm: SEQUENCE { id-mgf1, HashAlgorithm }.

            Expect (Data, Field.First, Field.Last, Sequence_Tag, Inner, R);
            if R = Rose.DER.Valid then
               Expect (Data, Inner.First, Inner.Last, Object_Id_Tag, Id, R);
            end if;
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif Inner.Last /= Field.Last then
               Result := Bad_Algorithm;
               return;
            elsif not Is_Valid_Object_Id (Data, Id) then
               Result := Not_DER;
               return;
            end if;

            if Is_Object_Id (Data, Id, MGF1) then
               declare
                  Hash_Id : Element;
               begin
                  Expect (Data, Id.Last + 1, Inner.Last, Sequence_Tag,
                          Hash_Id, R);
                  if R /= Rose.DER.Valid then
                     Result := To_Status (R);
                     return;
                  elsif Hash_Id.Last /= Inner.Last then
                     Result := Bad_Algorithm;
                     return;
                  end if;
                  Read_Hash (Data, Hash_Id, Mask, Result);
                  if Result /= Valid then
                     return;
                  end if;
               end;
            end if;

         elsif Field.Kind.Number = 2 then
            Expect (Data, Field.First, Field.Last, Integer_Tag, Inner, R);
            if R /= Rose.DER.Valid then
               Result := To_Status (R);
               return;
            elsif Inner.Last /= Field.Last then
               Result := Bad_Algorithm;
               return;
            elsif not Is_Valid_Integer (Data, Inner) then
               Result := Not_DER;
               return;
            end if;
            Small_Integer (Data, Inner, Salt, Valid_Salt);
            if not Valid_Salt then
               Result := Bad_Algorithm;
               return;
            end if;

         else
            --  The only trailer is the default, which DER leaves out.

            Result := Not_DER;
            return;
         end if;

         Next_Tag := Field.Kind.Number + 1;
         Position := Field.Last + 1;
      end loop;

      if Hash = Mask then
         Kind := (case Hash is
                     when Hash_256 =>
                       (if Salt = 32 then RSA_PSS_SHA256 else Unknown),
                     when Hash_384 =>
                       (if Salt = 48 then RSA_PSS_SHA384 else Unknown),
                     when Hash_512 =>
                       (if Salt = 64 then RSA_PSS_SHA512 else Unknown),
                     when Other_Hash => Unknown);
      end if;

      Result := Valid;
   end Read_PSS;

   --------------
   -- Read_TBS --
   --------------

   procedure Read_TBS
     (Data      : Storage_Array;
      TBS       : Element;
      Cert      : in out Certificate;
      Algorithm : out Element;
      Result    : out Status)
   is
      --  TBSCertificate ::= SEQUENCE {
      --    version         (0) EXPLICIT Version DEFAULT v1,
      --    serialNumber    CertificateSerialNumber,
      --    signature       AlgorithmIdentifier,
      --    issuer          Name,
      --    validity        Validity,
      --    subject         Name,
      --    subjectPublicKeyInfo SubjectPublicKeyInfo,
      --    issuerUniqueID  (1) IMPLICIT UniqueIdentifier OPTIONAL,
      --    subjectUniqueID (2) IMPLICIT UniqueIdentifier OPTIONAL,
      --    extensions      (3) EXPLICIT Extensions OPTIONAL }

      Position : Storage_Offset := TBS.First;
      Item     : Element;
      Inner    : Element;
      Time     : Element;
      Version  : Natural;
      Valid_Version : Boolean;
      Next_Tag : Tag_Number := 1;
      Valid_Time : Boolean;
      R        : Rose.DER.Status;
   begin
      Algorithm := (others => <>);

      Read (Data, Position, TBS.Last, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;

      if Item.Kind = Context (0, True) then
         Expect (Data, Item.First, Item.Last, Integer_Tag, Inner, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Inner.Last /= Item.Last then
            Result := Bad_Structure;
            return;
         elsif not Is_Valid_Integer (Data, Inner) then
            Result := Not_DER;
            return;
         end if;

         Small_Integer (Data, Inner, Version, Valid_Version);
         if Valid_Version and then Version = 0 then
            --  v1 is the default, which DER leaves out.

            Result := Not_DER;
            return;
         elsif not Valid_Version or else Version > 2 then
            Result := Bad_Version;
            return;
         end if;

         Cert.Version := Version + 1;
         Position := Item.Last + 1;
      end if;

      --  serialNumber: RFC 5280, 4.1.2.2, no longer than 20 bytes.

      Expect (Data, Position, TBS.Last, Integer_Tag, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      elsif not Is_Valid_Integer (Data, Item) then
         Result := Not_DER;
         return;
      elsif Length (Item) > 20 then
         Result := Bad_Serial;
         return;
      end if;
      Cert.Serial := (Item.First, Item.Last);

      Expect (Data, Item.Last + 1, TBS.Last, Sequence_Tag, Algorithm, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;

      Expect (Data, Algorithm.Last + 1, TBS.Last, Sequence_Tag, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;
      Check_Name (Data, Item, Result);
      if Result /= Valid then
         return;
      end if;
      Cert.Issuer := (Item.Start, Item.Last);

      --  Validity ::= SEQUENCE { notBefore Time, notAfter Time }

      Expect (Data, Item.Last + 1, TBS.Last, Sequence_Tag, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;

      Position := Item.First;
      for Bound in 1 .. 2 loop
         pragma Loop_Invariant
           (Position >= Item.First and then Position <= Item.Last + 1);

         Read (Data, Position, Item.Last, Time, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Time.Kind /= UTC_Time_Tag
           and then Time.Kind /= Generalized_Time_Tag
         then
            Result := Bad_Structure;
            return;
         end if;

         if Bound = 1 then
            Time_Value (Data, Time, Cert.Not_Before, Valid_Time);
         else
            Time_Value (Data, Time, Cert.Not_After, Valid_Time);
         end if;
         if not Valid_Time then
            Result := Bad_Time;
            return;
         end if;

         Position := Time.Last + 1;
      end loop;

      if Position /= Item.Last + 1 then
         Result := Bad_Structure;
         return;
      end if;

      Expect (Data, Item.Last + 1, TBS.Last, Sequence_Tag, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;
      Check_Name (Data, Item, Result);
      if Result /= Valid then
         return;
      end if;
      Cert.Subject := (Item.Start, Item.Last);

      Expect (Data, Item.Last + 1, TBS.Last, Sequence_Tag, Item, R);
      if R /= Rose.DER.Valid then
         Result := To_Status (R);
         return;
      end if;
      Read_Key (Data, Item, Cert, Result);
      if Result /= Valid then
         return;
      end if;

      Position := Item.Last + 1;
      while Position <= TBS.Last loop
         pragma Loop_Invariant
           (Position >= TBS.First and then Position <= TBS.Last + 1);

         Read (Data, Position, TBS.Last, Item, R);
         if R /= Rose.DER.Valid then
            Result := To_Status (R);
            return;
         elsif Item.Kind.Class /= Context_Specific
           or else Item.Kind.Number < Next_Tag
           or else Item.Kind.Number > 3
           or else Item.Kind.Constructed /= (Item.Kind.Number = 3)
         then
            Result := Bad_Structure;
            return;
         elsif Cert.Version = 1
           or else (Item.Kind.Number = 3 and then Cert.Version /= 3)
         then
            Result := Bad_Version;
            return;
         end if;

         if Item.Kind.Number = 3 then
            Read_Extensions (Data, Item, Cert, Result);
            if Result /= Valid then
               return;
            end if;
         elsif not Is_Valid_Bit_String (Data, Item) then
            Result := Not_DER;
            return;
         end if;

         Next_Tag := Item.Kind.Number + 1;
         Position := Item.Last + 1;
      end loop;

      Result := Valid;
   end Read_TBS;

   ----------------
   -- Same_Bytes --
   ----------------

   function Same_Bytes
     (Data        : Storage_Array;
      Left, Right : Element)
      return Boolean
   is
   begin
      if Left.Start < Data'First
        or else Right.Start < Data'First
        or else Left.Start > Left.Last
        or else Right.Start > Right.Last
        or else Left.Last - Left.Start /= Right.Last - Right.Start
      then
         return False;
      end if;

      for I in 0 .. Left.Last - Left.Start loop
         if Data (Left.Start + I) /= Data (Right.Start + I) then
            return False;
         end if;
      end loop;

      return True;
   end Same_Bytes;

end Rose.X509;
