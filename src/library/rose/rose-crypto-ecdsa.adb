with Rose.Crypto.Big_Numbers;

package body Rose.Crypto.ECDSA is

   use System.Storage_Elements;

   package Big renames Rose.Crypto.Big_Numbers;

   subtype Number is Big.Number;

   type Parameter is (P, N, B, GX, GY);
   --  A curve's prime, the order of its base point, b in
   --  y ** 2 = x ** 3 - 3 * x + b, and its base point G.

   type Curve_Data (Length : Big.Limb_Count) is
      record
         Field : Big.Modulus (Length);
         --  Arithmetic on coordinates, modulo P.
         Order : Big.Modulus (Length);
         --  Arithmetic on scalars, modulo N.
         B     : Number (Length);
         One   : Number (Length);
         --  In Montgomery form, modulo P.
      end record;

   type Point (Length : Big.Limb_Count) is
      record
         X, Y, Z : Number (Length);
      end record;
   --  A point in Jacobian coordinates, (X / Z ** 2, Y / Z ** 3), each in
   --  Montgomery form modulo P. Z is zero at the point at infinity.

   function Data_Of (On : Curve) return Curve_Data;

   function Double
     (Data : Curve_Data;
      Item : Point)
      return Point;
   --  2 * Item.

   function From_Hex (Text : String) return Storage_Array;

   function Hex_Of
     (On    : Curve;
      Which : Parameter)
      return String;

   function Is_Infinity (Item : Point) return Boolean
   is (Big.Is_Zero (Item.Z));

   function Limbs_Of (On : Curve) return Big.Limb_Count
   is (Big.Limbs_For (Coordinate_Length (On)));

   function Number_Of
     (On    : Curve;
      Which : Parameter)
      return Number;

   function On_Curve
     (Data : Curve_Data;
      X, Y : Number)
      return Boolean;
   --  True if (X, Y), in Montgomery form, is on the curve.

   function Sum
     (Data        : Curve_Data;
      Left, Right : Point)
      return Point;
   --  Left + Right.

   function Verify_Values
     (On         : Curve;
      Public_Key : Storage_Array;
      Digest     : Storage_Array;
      R_Bytes    : Storage_Array;
      S_Bytes    : Storage_Array)
      return Boolean;
   --  Verify, with r and s as unsigned big-endian bytes of any length.

   -------------
   -- Data_Of --
   -------------

   function Data_Of (On : Curve) return Curve_Data is
      Length : constant Big.Limb_Count := Limbs_Of (On);
      Field  : constant Big.Modulus := Big.To_Modulus (Number_Of (On, P));
   begin
      return (Length => Length,
              Field  => Field,
              Order  => Big.To_Modulus (Number_Of (On, N)),
              B      => Big.To_Montgomery (Number_Of (On, B), Field),
              One    => Big.To_Montgomery (Big.One (Length), Field));
   end Data_Of;

   ------------
   -- Double --
   ------------

   --  dbl-2001-b of the Explicit-Formulas Database, for a = -3.

   function Double
     (Data : Curve_Data;
      Item : Point)
      return Point
   is
      function "+" (Left, Right : Number) return Number
      is (Big.Add (Left, Right, Data.Field));

      function "-" (Left, Right : Number) return Number
      is (Big.Subtract (Left, Right, Data.Field));

      function "*" (Left, Right : Number) return Number
      is (Big.Multiply (Left, Right, Data.Field));

   begin
      if Is_Infinity (Item) then
         return Item;
      end if;

      declare
         Delta_Z : constant Number := Item.Z * Item.Z;
         Gamma   : constant Number := Item.Y * Item.Y;
         Beta    : constant Number := Item.X * Gamma;
         Alpha_1 : constant Number :=
                     (Item.X - Delta_Z) * (Item.X + Delta_Z);
         Alpha   : constant Number := Alpha_1 + Alpha_1 + Alpha_1;
         Beta_2  : constant Number := Beta + Beta;
         Beta_4  : constant Number := Beta_2 + Beta_2;
         Beta_8  : constant Number := Beta_4 + Beta_4;
         X       : constant Number := Alpha * Alpha - Beta_8;
         Y_Z     : constant Number := Item.Y + Item.Z;
         Z       : constant Number := Y_Z * Y_Z - Gamma - Delta_Z;
         Square  : constant Number := Gamma * Gamma;
         Twice   : constant Number := Square + Square;
         Four    : constant Number := Twice + Twice;
         Eight   : constant Number := Four + Four;
         --  2, 4 and 8 times Gamma ** 2.
         Y       : constant Number := Alpha * (Beta_4 - X) - Eight;
      begin
         return (Item.Length, X, Y, Z);
      end;
   end Double;

   --------------
   -- From_Hex --
   --------------

   function From_Hex (Text : String) return Storage_Array is

      function Digit (Item : Character) return Storage_Element
      is (if Item in '0' .. '9'
          then Character'Pos (Item) - Character'Pos ('0')
          else Character'Pos (Item) - Character'Pos ('a') + 10);

      Result : Storage_Array (1 .. Text'Length / 2);
   begin
      for I in Result'Range loop
         declare
            Next : constant Positive := Text'First + 2 * Natural (I - 1);
         begin
            Result (I) := 16 * Digit (Text (Next)) + Digit (Text (Next + 1));
         end;
      end loop;
      return Result;
   end From_Hex;

   ------------
   -- Hex_Of --
   ------------

   --  SEC 2, version 2.0, 2.4.2 and 2.5.1.

   function Hex_Of
     (On    : Curve;
      Which : Parameter)
      return String
   is
   begin
      case On is
         when P_256 =>
            case Which is
               when P =>
                  return "ffffffff00000001000000000000000000000000"
                    & "ffffffffffffffffffffffff";
               when N =>
                  return "ffffffff00000000ffffffffffffffffbce6faad"
                    & "a7179e84f3b9cac2fc632551";
               when B =>
                  return "5ac635d8aa3a93e7b3ebbd55769886bc651d06b0"
                    & "cc53b0f63bce3c3e27d2604b";
               when GX =>
                  return "6b17d1f2e12c4247f8bce6e563a440f277037d81"
                    & "2deb33a0f4a13945d898c296";
               when GY =>
                  return "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce3357"
                    & "6b315ececbb6406837bf51f5";
            end case;

         when P_384 =>
            case Which is
               when P =>
                  return "ffffffffffffffffffffffffffffffffffffffff"
                    & "fffffffffffffffffffffffeffffffff00000000"
                    & "00000000ffffffff";
               when N =>
                  return "ffffffffffffffffffffffffffffffffffffffff"
                    & "ffffffffc7634d81f4372ddf581a0db248b0a77a"
                    & "ecec196accc52973";
               when B =>
                  return "b3312fa7e23ee7e4988e056be3f82d19181d9c6e"
                    & "fe8141120314088f5013875ac656398d8a2ed19d"
                    & "2a85c8edd3ec2aef";
               when GX =>
                  return "aa87ca22be8b05378eb1c71ef320ad746e1d3b62"
                    & "8ba79b9859f741e082542a385502f25dbf55296c"
                    & "3a545e3872760ab7";
               when GY =>
                  return "3617de4a96262c6f5d9e98bf9292dc29f8f41dbd"
                    & "289a147ce9da3113b5f0b8c00a60b1ce1d7e819d"
                    & "7a431d7c90ea0e5f";
            end case;
      end case;
   end Hex_Of;

   ---------------
   -- Number_Of --
   ---------------

   function Number_Of
     (On    : Curve;
      Which : Parameter)
      return Number
   is
      Result : Number (Limbs_Of (On));
      Fits   : Boolean;
   begin
      Big.From_Bytes (From_Hex (Hex_Of (On, Which)), Result, Fits);
      pragma Assert (Fits);
      return Result;
   end Number_Of;

   --------------
   -- On_Curve --
   --------------

   function On_Curve
     (Data : Curve_Data;
      X, Y : Number)
      return Boolean
   is
      function "+" (Left, Right : Number) return Number
      is (Big.Add (Left, Right, Data.Field));

      function "-" (Left, Right : Number) return Number
      is (Big.Subtract (Left, Right, Data.Field));

      function "*" (Left, Right : Number) return Number
      is (Big.Multiply (Left, Right, Data.Field));

      Three_X : constant Number := X + X + X;
   begin
      return Big."=" (Y * Y, X * X * X - Three_X + Data.B);
   end On_Curve;

   ---------
   -- Sum --
   ---------

   --  add-2007-bl of the Explicit-Formulas Database, which needs Left and
   --  Right to differ: when they are the same point, Double.

   function Sum
     (Data        : Curve_Data;
      Left, Right : Point)
      return Point
   is
      function "+" (X, Y : Number) return Number
      is (Big.Add (X, Y, Data.Field));

      function "-" (X, Y : Number) return Number
      is (Big.Subtract (X, Y, Data.Field));

      function "*" (X, Y : Number) return Number
      is (Big.Multiply (X, Y, Data.Field));

   begin
      if Is_Infinity (Left) then
         return Right;
      elsif Is_Infinity (Right) then
         return Left;
      end if;

      declare
         Z1_Z1 : constant Number := Left.Z * Left.Z;
         Z2_Z2 : constant Number := Right.Z * Right.Z;
         U1    : constant Number := Left.X * Z2_Z2;
         U2    : constant Number := Right.X * Z1_Z1;
         S1    : constant Number := Left.Y * Right.Z * Z2_Z2;
         S2    : constant Number := Right.Y * Left.Z * Z1_Z1;
         H     : constant Number := U2 - U1;
         R_1   : constant Number := S2 - S1;
         R     : constant Number := R_1 + R_1;
      begin
         if Big.Is_Zero (H) then
            if Big.Is_Zero (R) then
               return Double (Data, Left);
            else
               return (Left.Length, Data.One, Data.One,
                       Big.Zero (Left.Length));
            end if;
         end if;

         declare
            H_2  : constant Number := H + H;
            I    : constant Number := H_2 * H_2;
            J    : constant Number := H * I;
            V    : constant Number := U1 * I;
            X    : constant Number := R * R - J - V - V;
            S1_J : constant Number := S1 * J;
            Y    : constant Number := R * (V - X) - S1_J - S1_J;
            Z_Z  : constant Number := Left.Z + Right.Z;
            Z    : constant Number := (Z_Z * Z_Z - Z1_Z1 - Z2_Z2) * H;
         begin
            return (Left.Length, X, Y, Z);
         end;
      end;
   end Sum;

   ------------
   -- Verify --
   ------------

   function Verify
     (On         : Curve;
      Public_Key : Storage_Array;
      Digest     : Storage_Array;
      Signature  : Storage_Array)
      return Boolean
   is
      Length : constant Storage_Count := Coordinate_Length (On);
   begin
      return Signature'Length = 2 * Length
        and then Verify_Values
          (On, Public_Key, Digest,
           Signature (Signature'First .. Signature'First + Length - 1),
           Signature (Signature'First + Length .. Signature'Last));
   end Verify;

   ----------------
   -- Verify_DER --
   ----------------

   --  Every DER length here is below 128, so is one byte; a long form
   --  length would not be DER.

   function Verify_DER
     (On         : Curve;
      Public_Key : Storage_Array;
      Digest     : Storage_Array;
      Signature  : Storage_Array)
      return Boolean
   is
      Next : Storage_Offset := Signature'First;

      procedure Get_Integer
        (First, Last : out Storage_Offset;
         Valid       : out Boolean);
      --  Read an INTEGER at Next: its value is Signature (First .. Last),
      --  without the leading zero that a value with its top bit set has.

      -----------------
      -- Get_Integer --
      -----------------

      procedure Get_Integer
        (First, Last : out Storage_Offset;
         Valid       : out Boolean)
      is
         Length : Storage_Count;
      begin
         First := Next;
         Last := Next - 1;
         Valid := False;
         if Signature'Last - Next < 2
           or else Signature (Next) /= 16#02#
           or else Signature (Next + 1) not in 1 .. 127
         then
            return;
         end if;

         Length := Storage_Count (Signature (Next + 1));
         First := Next + 2;
         Last := First + Length - 1;
         if Last > Signature'Last
           or else Signature (First) >= 16#80#
           or else (Length > 1
                    and then Signature (First) = 0
                    and then Signature (First + 1) < 16#80#)
         then
            return;
         end if;

         Next := Last + 1;
         if Signature (First) = 0 and then Length > 1 then
            First := First + 1;
         end if;
         Valid := True;
      end Get_Integer;

      R_First, R_Last : Storage_Offset;
      S_First, S_Last : Storage_Offset;
      Valid           : Boolean;

   begin
      if Signature'Length < 2
        or else Signature (Next) /= 16#30#
        or else Signature (Next + 1) >= 16#80#
        or else Storage_Count (Signature (Next + 1)) /= Signature'Length - 2
      then
         return False;
      end if;

      Next := Next + 2;
      Get_Integer (R_First, R_Last, Valid);
      if not Valid then
         return False;
      end if;
      Get_Integer (S_First, S_Last, Valid);
      if not Valid or else Next /= Signature'Last + 1 then
         return False;
      end if;

      return Verify_Values
        (On, Public_Key, Digest,
         Signature (R_First .. R_Last), Signature (S_First .. S_Last));
   end Verify_DER;

   -------------------
   -- Verify_Values --
   -------------------

   --  FIPS 186-5, 6.4.2: with e the digest as a number, w = 1 / s mod n,
   --  u1 = e * w and u2 = r * w, the signature is good if the x-coordinate
   --  of u1 * G + u2 * Q, mod n, is r. Since that point is in Jacobian
   --  coordinates, compare r * Z ** 2 with X instead of dividing; and since
   --  x mod n is r if x is r or r + n, try r + n too when it is below P.

   function Verify_Values
     (On         : Curve;
      Public_Key : Storage_Array;
      Digest     : Storage_Array;
      R_Bytes    : Storage_Array;
      S_Bytes    : Storage_Array)
      return Boolean
   is
      Length : constant Storage_Count := Coordinate_Length (On);
      Limbs  : constant Big.Limb_Count := Limbs_Of (On);
      Data   : constant Curve_Data := Data_Of (On);
      P_N    : constant Number := Big.Value (Data.Field);
      N_N    : constant Number := Big.Value (Data.Order);
      Q_X    : Number (Limbs);
      Q_Y    : Number (Limbs);
      R      : Number (Limbs);
      S      : Number (Limbs);
      E      : Number (Limbs);
      Fits   : Boolean;
   begin
      if Public_Key'Length /= 1 + 2 * Length
        or else Public_Key (Public_Key'First) /= 16#04#
      then
         return False;
      end if;

      Big.From_Bytes
        (Public_Key (Public_Key'First + 1 .. Public_Key'First + Length),
         Q_X, Fits);
      Big.From_Bytes
        (Public_Key (Public_Key'First + Length + 1 .. Public_Key'Last),
         Q_Y, Fits);
      if not Big.Less_Than (Q_X, P_N) or else not Big.Less_Than (Q_Y, P_N)
      then
         return False;
      end if;

      Big.From_Bytes (R_Bytes, R, Fits);
      if not Fits or else Big.Is_Zero (R)
        or else not Big.Less_Than (R, N_N)
      then
         return False;
      end if;

      Big.From_Bytes (S_Bytes, S, Fits);
      if not Fits or else Big.Is_Zero (S)
        or else not Big.Less_Than (S, N_N)
      then
         return False;
      end if;

      Big.From_Bytes
        (Digest (Digest'First
                   .. Digest'First
                      + Storage_Count'Min (Digest'Length, Length) - 1),
         E, Fits);
      pragma Assert (Fits);
      E := Big.Reduce (E, Data.Order);

      declare
         Field  : Big.Modulus renames Data.Field;
         Order  : Big.Modulus renames Data.Order;
         Two    : constant Number :=
                    Big.Add (Big.One (Limbs), Big.One (Limbs), Order);
         W      : constant Number :=
                    Big.Power (S, Big.Subtract (Big.Zero (Limbs), Two, Order),
                               Order);
         U1     : constant Number :=
                    Big.Multiply (Big.To_Montgomery (E, Order), W, Order);
         U2     : constant Number :=
                    Big.Multiply (Big.To_Montgomery (R, Order), W, Order);
         Q_X_M  : constant Number := Big.To_Montgomery (Q_X, Field);
         Q_Y_M  : constant Number := Big.To_Montgomery (Q_Y, Field);
         G      : constant Point :=
                    (Limbs,
                     Big.To_Montgomery (Number_Of (On, GX), Field),
                     Big.To_Montgomery (Number_Of (On, GY), Field),
                     Data.One);
         Q      : constant Point := (Limbs, Q_X_M, Q_Y_M, Data.One);
         G_Q    : Point (Limbs);
         Result : Point :=
                    (Limbs, Data.One, Data.One, Big.Zero (Limbs));
         Bits   : constant Natural :=
                    Natural'Max (Big.Bit_Length (U1), Big.Bit_Length (U2));
      begin
         if not On_Curve (Data, Q_X_M, Q_Y_M) then
            return False;
         end if;

         G_Q := Sum (Data, G, Q);

         for I in reverse 0 .. Bits - 1 loop
            Result := Double (Data, Result);
            if Big.Bit (U1, I) then
               if Big.Bit (U2, I) then
                  Result := Sum (Data, Result, G_Q);
               else
                  Result := Sum (Data, Result, G);
               end if;
            elsif Big.Bit (U2, I) then
               Result := Sum (Data, Result, Q);
            end if;
         end loop;

         if Is_Infinity (Result) then
            return False;
         end if;

         declare
            Z_2      : constant Number :=
                         Big.Multiply (Result.Z, Result.Z, Field);
            P_Less_N : constant Number :=
                         Big.Subtract (Big.Zero (Limbs), N_N, Field);
         begin
            if Big."="
                 (Big.Multiply (Big.To_Montgomery (R, Field), Z_2, Field),
                  Result.X)
            then
               return True;
            end if;

            return Big.Less_Than (R, P_Less_N)
              and then Big."="
                (Big.Multiply
                   (Big.To_Montgomery (Big.Add (R, N_N, Field), Field),
                    Z_2, Field),
                 Result.X);
         end;
      end;
   end Verify_Values;

end Rose.Crypto.ECDSA;
