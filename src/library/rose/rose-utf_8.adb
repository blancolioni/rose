package body Rose.UTF_8 is

   procedure Start
     (Item   : in out Decoder;
      Byte   : Natural;
      Code   : out Code_Point;
      Result : out Decode_Result);
   --  Decode Byte as the start of a sequence: Decoded if it is a sequence
   --  of one byte, Not_UTF_8 if it can't start one.

   ------------
   -- Decode --
   ------------

   procedure Decode
     (Item   : in out Decoder;
      Byte   : Character;
      Code   : out Code_Point;
      Result : out Decode_Result)
   is
      B : constant Natural := Character'Pos (Byte);
   begin
      Code := Replacement;
      Result := Incomplete;

      if Item.Need = 0 then
         Start (Item, B, Code, Result);

      elsif B in 16#80# .. 16#BF# then
         Item.Code := Item.Code * 64 + B mod 64;
         Item.Need := Item.Need - 1;
         if Item.Need = 0 then

            --  The sequence is complete. The shortest form is the only
            --  valid one (RFC 3629, section 3).

            declare
               Least : constant Natural :=
                 (case Item.Length is
                     when 2      => 16#80#,
                     when 3      => 16#800#,
                     when others => 16#1_0000#);
            begin
               if Item.Code >= Least and then Is_Character (Item.Code) then
                  Code := Code_Point (Item.Code);
                  Result := Decoded;
               else
                  Result := Not_UTF_8;
               end if;
            end;
            Item := (others => <>);
         end if;

      else

         --  Byte breaks off the sequence, which isn't UTF-8.

         Item := (others => <>);
         Result := Not_UTF_8;
      end if;
   end Decode;

   ------------
   -- Encode --
   ------------

   function Encode (Code : Code_Point) return String is
      C : constant Natural := Natural (Code);
   begin
      if C < 16#80# then
         return (1 => Character'Val (C));
      elsif C < 16#800# then
         return (Character'Val (16#C0# + C / 64),
                 Character'Val (16#80# + C mod 64));
      elsif C < 16#1_0000# then
         return (Character'Val (16#E0# + C / 4096),
                 Character'Val (16#80# + C / 64 mod 64),
                 Character'Val (16#80# + C mod 64));
      else
         return (Character'Val (16#F0# + C / 262_144),
                 Character'Val (16#80# + C / 4096 mod 64),
                 Character'Val (16#80# + C / 64 mod 64),
                 Character'Val (16#80# + C mod 64));
      end if;
   end Encode;

   ----------
   -- Feed --
   ----------

   procedure Feed
     (Item   : in out Decoder;
      Byte   : Character;
      First  : out Code_Point;
      Second : out Code_Point;
      Count  : out Output_Count)
   is
      Was_Pending : constant Boolean := Item.Need > 0;
      Result      : Decode_Result;
   begin
      Second := Replacement;
      Decode (Item, Byte, First, Result);

      case Result is
         when Incomplete =>
            Count := 0;
         when Decoded =>
            Count := 1;
         when Not_UTF_8 =>
            Count := 1;

            --  A byte that breaks off a sequence starts again itself.

            if Was_Pending
              and then Character'Pos (Byte) not in 16#80# .. 16#BF#
            then
               Start (Item, Character'Pos (Byte), Second, Result);
               if Result /= Incomplete then
                  Count := 2;
               end if;
            end if;
      end case;
   end Feed;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item   : in out Decoder;
      Byte   : Natural;
      Code   : out Code_Point;
      Result : out Decode_Result)
   is
   begin
      Code := Replacement;
      Result := Incomplete;

      case Byte is
         when 16#00# .. 16#7F# =>
            Code := Code_Point (Byte);
            Result := Decoded;
         when 16#C2# .. 16#DF# =>
            Item := (Code => Byte mod 32, Need => 1, Length => 2);
         when 16#E0# .. 16#EF# =>
            Item := (Code => Byte mod 16, Need => 2, Length => 3);
         when 16#F0# .. 16#F4# =>
            Item := (Code => Byte mod 8, Need => 3, Length => 4);
         when others =>

            --  A continuation byte with no start, C0 and C1, which only
            --  start overlong forms, and bytes past F4, which start code
            --  points past 16#10_FFFF# or nothing.

            Result := Not_UTF_8;
      end case;
   end Start;

end Rose.UTF_8;
