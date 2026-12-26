with Z_Machine.Text;

package body Z_Machine.Dictionary is

   use Z_Machine.Memory;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Story : Story_Memory;
      Text  : String)
      return Address
   is
      Table        : constant Address :=
                       Address (Get_Word (Story, Header_Dictionary));
      Separators   : constant Address :=
                       Address (Get_Byte (Story, Table));
      Entry_Length : constant Address :=
                       Address (Get_Byte (Story, Table + 1 + Separators));
      Entry_Count  : constant Natural :=
                       abs To_Integer
                         (Get_Word (Story, Table + 2 + Separators));
      First_Entry  : constant Address := Table + 4 + Separators;
      Encoded      : constant Z_Machine.Text.Encoded_Word :=
                       Z_Machine.Text.Encode (Text);
   begin
      for I in 0 .. Address (Entry_Count) - 1 loop
         declare
            Item : constant Address := First_Entry + I * Entry_Length;
         begin
            if Get_Word (Story, Item) = Encoded (1)
              and then Get_Word (Story, Item + 2) = Encoded (2)
            then
               return Item;
            end if;
         end;
      end loop;
      return 0;
   end Lookup;

   --------------
   -- Tokenise --
   --------------

   procedure Tokenise
     (Story        : in out Story_Memory;
      Text_Buffer  : Address;
      Parse_Buffer : Address)
   is
      Table      : constant Address :=
                     Address (Get_Word (Story, Header_Dictionary));
      Separators : constant Address := Address (Get_Byte (Story, Table));
      Max_Words  : constant Natural :=
                     Natural (Get_Byte (Story, Parse_Buffer));
      Count      : Natural := 0;
      Current    : Address := Text_Buffer + 1;

      function Is_Separator (Ch : Byte) return Boolean;
      --  True if Ch is one of the dictionary's separators.

      procedure Add_Word
        (Start  : Address;
         Length : Address);
      --  Add the word of Length bytes at Start to the parse buffer.

      --------------
      -- Add_Word --
      --------------

      procedure Add_Word
        (Start  : Address;
         Length : Address)
      is
         Text  : String (1 .. Natural (Length));
         Block : constant Address := Parse_Buffer + 2 + 4 * Address (Count);
      begin
         if Count >= Max_Words then
            return;
         end if;

         for I in Text'Range loop
            Text (I) :=
              Character'Val (Get_Byte (Story, Start + Address (I) - 1));
         end loop;

         Set_Word (Story, Block, Word (Lookup (Story, Text)));
         Set_Byte (Story, Block + 2, Byte (Length mod 256));
         Set_Byte (Story, Block + 3, Byte ((Start - Text_Buffer) mod 256));
         Count := Count + 1;
      end Add_Word;

      ------------------
      -- Is_Separator --
      ------------------

      function Is_Separator (Ch : Byte) return Boolean is
      begin
         for I in 1 .. Separators loop
            if Get_Byte (Story, Table + I) = Ch then
               return True;
            end if;
         end loop;
         return False;
      end Is_Separator;

      Ch : Byte;

   begin
      loop
         Ch := Get_Byte (Story, Current);
         exit when Ch = 0;

         if Ch = 32 then
            Current := Current + 1;
         elsif Is_Separator (Ch) then
            Add_Word (Current, 1);
            Current := Current + 1;
         else
            declare
               Start : constant Address := Current;
            begin
               loop
                  Current := Current + 1;
                  Ch := Get_Byte (Story, Current);
                  exit when Ch = 0 or else Ch = 32 or else Is_Separator (Ch);
               end loop;
               Add_Word (Start, Current - Start);
            end;
         end if;
      end loop;

      Set_Byte (Story, Parse_Buffer + 1, Byte (Count));
   end Tokenise;

end Z_Machine.Dictionary;
