package body Rose.Lists.Json is

   use type Interfaces.Unsigned_64;

   Replacement : constant String :=
     Character'Val (16#EF#) & Character'Val (16#BF#) & Character'Val (16#BD#);
   --  U+FFFD in UTF-8.

   Hex : constant String := "0123456789abcdef";

   function Sequence_Length
     (Item  : String;
      Index : Positive)
      return Natural;
   --  The length of the valid UTF-8 sequence at Item (Index), or zero if
   --  there isn't one.

   procedure Append_UTF_8
     (Result : in out Unbounded_String;
      Code   : Natural);
   --  The code point Code, in UTF-8.

   -------------------
   -- Append_String --
   -------------------

   procedure Append_String
     (Result : in out Unbounded_String;
      Item   : String)
   is
      Index : Positive := Item'First;
   begin
      Append (Result, '"');
      while Index <= Item'Last loop
         declare
            Ch   : constant Character := Item (Index);
            Code : constant Natural := Character'Pos (Ch);
         begin
            if Code < 16#80# then
               case Ch is
                  when '"' =>
                     Append (Result, "\""");
                  when '\' =>
                     Append (Result, "\\");
                  when Character'Val (8) =>
                     Append (Result, "\b");
                  when Character'Val (9) =>
                     Append (Result, "\t");
                  when Character'Val (10) =>
                     Append (Result, "\n");
                  when Character'Val (12) =>
                     Append (Result, "\f");
                  when Character'Val (13) =>
                     Append (Result, "\r");
                  when others =>
                     if Code < 16#20# then
                        Append (Result, "\u00");
                        Append (Result, Hex (Code / 16 + 1));
                        Append (Result, Hex (Code mod 16 + 1));
                     else
                        Append (Result, Ch);
                     end if;
               end case;
               Index := Index + 1;
            else
               declare
                  Length : constant Natural := Sequence_Length (Item, Index);
               begin
                  if Length = 0 then
                     Append (Result, Replacement);
                     Index := Index + 1;
                  else
                     Append (Result, Item (Index .. Index + Length - 1));
                     Index := Index + Length;
                  end if;
               end;
            end if;
         end;
      end loop;
      Append (Result, '"');
   end Append_String;

   ------------------
   -- Append_UTF_8 --
   ------------------

   procedure Append_UTF_8
     (Result : in out Unbounded_String;
      Code   : Natural)
   is
      function Byte (Value : Natural) return Character
      is (Character'Val (Value));
   begin
      if Code < 16#80# then
         Append (Result, Byte (Code));
      elsif Code < 16#800# then
         Append (Result, Byte (16#C0# + Code / 64));
         Append (Result, Byte (16#80# + Code mod 64));
      elsif Code < 16#1_0000# then
         Append (Result, Byte (16#E0# + Code / 4096));
         Append (Result, Byte (16#80# + Code / 64 mod 64));
         Append (Result, Byte (16#80# + Code mod 64));
      else
         Append (Result, Byte (16#F0# + Code / 262_144));
         Append (Result, Byte (16#80# + Code / 4096 mod 64));
         Append (Result, Byte (16#80# + Code / 64 mod 64));
         Append (Result, Byte (16#80# + Code mod 64));
      end if;
   end Append_UTF_8;

   ------------
   -- Expect --
   ------------

   procedure Expect
     (S  : in out Scanner;
      Ch : Character)
   is
   begin
      Skip_Space (S);
      if Peek (S) /= Ch then
         raise Format_Error with "expected '" & Ch & "'";
      end if;
      S.Index := S.Index + 1;
   end Expect;

   ------------
   -- Finish --
   ------------

   procedure Finish (S : in out Scanner) is
   begin
      Skip_Space (S);
      if not At_End (S) then
         raise Format_Error with "text after the value";
      end if;
   end Finish;

   ------------------
   -- Parse_Number --
   ------------------

   procedure Parse_Number
     (S        : in out Scanner;
      Negative : out Boolean;
      Value    : out Unsigned_64)
   is
      Digits_Seen : Natural := 0;
   begin
      Skip_Space (S);
      Negative := Peek (S) = '-';
      if Negative then
         S.Index := S.Index + 1;
      end if;

      Value := 0;
      while Peek (S) in '0' .. '9' loop
         declare
            Digit : constant Unsigned_64 :=
              Character'Pos (Peek (S)) - Character'Pos ('0');
         begin
            if Digits_Seen = 1 and then Value = 0 then
               raise Format_Error with "a number with a leading zero";
            elsif Value > (Unsigned_64'Last - Digit) / 10 then
               raise Format_Error with "a number too large";
            end if;
            Value := Value * 10 + Digit;
            Digits_Seen := Digits_Seen + 1;
            S.Index := S.Index + 1;
         end;
      end loop;

      if Digits_Seen = 0 then
         raise Format_Error with "expected a number";
      elsif Peek (S) in '.' | 'e' | 'E' then
         raise Format_Error with "a number with a fraction or an exponent";
      end if;
   end Parse_Number;

   ------------------
   -- Parse_String --
   ------------------

   function Parse_String (S : in out Scanner) return String is
      Result : Unbounded_String;

      function Hex_Digits return Natural;
      --  The four hexadecimal digits at Index.

      ----------------
      -- Hex_Digits --
      ----------------

      function Hex_Digits return Natural is
         Code : Natural := 0;
      begin
         for I in 1 .. 4 loop
            declare
               Ch : constant Character := Peek (S);
            begin
               Code := Code * 16
                 + (case Ch is
                       when '0' .. '9' =>
                         Character'Pos (Ch) - Character'Pos ('0'),
                       when 'a' .. 'f' =>
                         Character'Pos (Ch) - Character'Pos ('a') + 10,
                       when 'A' .. 'F' =>
                         Character'Pos (Ch) - Character'Pos ('A') + 10,
                       when others =>
                         raise Format_Error with "a bad \u escape");
               S.Index := S.Index + 1;
            end;
         end loop;
         return Code;
      end Hex_Digits;

   begin
      Expect (S, '"');
      loop
         if At_End (S) then
            raise Format_Error with "a string with no end";
         end if;

         declare
            Ch : constant Character := Peek (S);
         begin
            if Ch = '"' then
               S.Index := S.Index + 1;
               exit;
            elsif Character'Pos (Ch) < 16#20# then
               raise Format_Error with "a control character in a string";
            elsif Ch = '\' then
               S.Index := S.Index + 1;
               declare
                  Escape : constant Character := Peek (S);
               begin
                  S.Index := S.Index + 1;
                  case Escape is
                     when '"' | '\' | '/' =>
                        Append (Result, Escape);
                     when 'b' =>
                        Append (Result, Character'Val (8));
                     when 'f' =>
                        Append (Result, Character'Val (12));
                     when 'n' =>
                        Append (Result, Character'Val (10));
                     when 'r' =>
                        Append (Result, Character'Val (13));
                     when 't' =>
                        Append (Result, Character'Val (9));
                     when 'u' =>
                        declare
                           Code : Natural := Hex_Digits;
                        begin
                           if Code in 16#DC00# .. 16#DFFF# then
                              raise Format_Error with "a lone surrogate";
                           elsif Code in 16#D800# .. 16#DBFF# then
                              if Peek (S) /= '\' then
                                 raise Format_Error with "a lone surrogate";
                              end if;
                              S.Index := S.Index + 1;
                              if Peek (S) /= 'u' then
                                 raise Format_Error with "a lone surrogate";
                              end if;
                              S.Index := S.Index + 1;
                              declare
                                 Low : constant Natural := Hex_Digits;
                              begin
                                 if Low not in 16#DC00# .. 16#DFFF# then
                                    raise Format_Error
                                      with "a lone surrogate";
                                 end if;
                                 Code := 16#1_0000#
                                   + (Code - 16#D800#) * 1024
                                   + (Low - 16#DC00#);
                              end;
                           end if;
                           Append_UTF_8 (Result, Code);
                        end;
                     when others =>
                        raise Format_Error with "a bad escape";
                  end case;
               end;
            else
               declare
                  Length : constant Natural :=
                    Sequence_Length (S.Text, S.Index);
               begin
                  if Length = 0 then
                     raise Format_Error with "a string that isn't UTF-8";
                  end if;
                  Append (Result, S.Text (S.Index .. S.Index + Length - 1));
                  S.Index := S.Index + Length;
               end;
            end if;
         end;
      end loop;
      return To_String (Result);
   end Parse_String;

   ---------------------
   -- Sequence_Length --
   ---------------------

   function Sequence_Length
     (Item  : String;
      Index : Positive)
      return Natural
   is
      Lead   : constant Natural := Character'Pos (Item (Index));
      Length : Natural;
      Code   : Natural;
   begin
      if Lead < 16#80# then
         return 1;
      elsif Lead in 16#C2# .. 16#DF# then
         Length := 2;
         Code := Lead mod 32;
      elsif Lead in 16#E0# .. 16#EF# then
         Length := 3;
         Code := Lead mod 16;
      elsif Lead in 16#F0# .. 16#F4# then
         Length := 4;
         Code := Lead mod 8;
      else
         return 0;
      end if;

      if Index + Length - 1 > Item'Last then
         return 0;
      end if;

      for I in Index + 1 .. Index + Length - 1 loop
         if Character'Pos (Item (I)) not in 16#80# .. 16#BF# then
            return 0;
         end if;
         Code := Code * 64 + Character'Pos (Item (I)) mod 64;
      end loop;

      --  No overlong form, surrogate, or code point past U+10FFFF.

      if (Length = 3 and then Code < 16#800#)
        or else (Length = 4 and then Code < 16#1_0000#)
        or else Code in 16#D800# .. 16#DFFF#
        or else Code > 16#10_FFFF#
      then
         return 0;
      end if;
      return Length;
   end Sequence_Length;

   ----------------
   -- Skip_Space --
   ----------------

   procedure Skip_Space (S : in out Scanner) is
   begin
      while not At_End (S)
        and then Peek (S) in ' ' | Character'Val (9) | Character'Val (10)
                            | Character'Val (13)
      loop
         S.Index := S.Index + 1;
      end loop;
   end Skip_Space;

   ----------------
   -- Skip_Value --
   ----------------

   procedure Skip_Value (S : in out Scanner) is
   begin
      Skip_Space (S);
      case Peek (S) is
         when '"' =>
            declare
               Skipped : constant String := Parse_String (S);
               pragma Unreferenced (Skipped);
            begin
               null;
            end;
         when '{' | '[' =>
            declare
               Closing : constant Character :=
                 (if Peek (S) = '{' then '}' else ']');
            begin
               S.Index := S.Index + 1;
               Skip_Space (S);
               if Peek (S) = Closing then
                  S.Index := S.Index + 1;
                  return;
               end if;
               loop
                  if Closing = '}' then
                     declare
                        Name : constant String := Parse_String (S);
                        pragma Unreferenced (Name);
                     begin
                        Expect (S, ':');
                     end;
                  end if;
                  Skip_Value (S);
                  Skip_Space (S);
                  exit when Peek (S) = Closing;
                  Expect (S, ',');
               end loop;
               S.Index := S.Index + 1;
            end;
         when '-' | '0' .. '9' =>
            S.Index := S.Index + 1;
            while Peek (S) in '0' .. '9' | '.' | 'e' | 'E' | '+' | '-' loop
               S.Index := S.Index + 1;
            end loop;
         when others =>
            if S.Index + 3 <= S.Last
              and then S.Text (S.Index .. S.Index + 3) in "true" | "null"
            then
               S.Index := S.Index + 4;
            elsif S.Index + 4 <= S.Last
              and then S.Text (S.Index .. S.Index + 4) = "false"
            then
               S.Index := S.Index + 5;
            else
               raise Format_Error with "expected a value";
            end if;
      end case;
   end Skip_Value;

   -------------------
   -- Unsigned_Text --
   -------------------

   function Unsigned_Text (Item : Unsigned_64) return String is
      Result : String (1 .. 20);
      First  : Positive := Result'Last + 1;
      Rest   : Unsigned_64 := Item;
   begin
      loop
         First := First - 1;
         Result (First) := Character'Val (48 + Natural (Rest mod 10));
         Rest := Rest / 10;
         exit when Rest = 0;
      end loop;
      return Result (First .. Result'Last);
   end Unsigned_Text;

end Rose.Lists.Json;
