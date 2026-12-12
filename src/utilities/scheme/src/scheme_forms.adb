package body Scheme_Forms is

   Ends_Inside : exception;
   --  The text ends before the form, or a block comment, does.

   function Is_Delimiter (C : Character) return Boolean
   is (C in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF
          | '(' | ')' | '[' | ']' | '"' | ';' | '|');
   --  What ends an identifier or a number (R7RS, section 7.1.1).

   procedure Skip_Atmosphere
     (Text : String;
      Next : in out Positive);
   --  Move Next past white space, comments and datum comments.

   function After_Datum
     (Text  : String;
      Start : Positive)
      return Positive;
   --  The index after the datum that starts at Text (Start).

   function After_Prefixed
     (Text  : String;
      Start : Positive)
      return Positive;
   --  The index after the datum that a prefix, such as a quote, ending
   --  at Start - 1 applies to.

   function After_List
     (Text  : String;
      Start : Positive)
      return Positive;
   --  The index after the closing bracket of a list or vector whose
   --  elements start at Start.

   function After_Quoted
     (Text  : String;
      Start : Positive;
      Quote : Character)
      return Positive;
   --  The index after the Quote that closes a string or a symbol in bars
   --  whose characters start at Start.

   -----------------
   -- After_Datum --
   -----------------

   function After_Datum
     (Text  : String;
      Start : Positive)
      return Positive
   is
      Next : Positive := Start;
   begin
      case Text (Start) is
         when '(' | '[' =>
            return After_List (Text, Start + 1);
         when ')' | ']' =>
            return Start + 1;
         when '"' | '|' =>
            return After_Quoted (Text, Start + 1, Text (Start));
         when ''' | '`' =>
            return After_Prefixed (Text, Start + 1);
         when ',' =>
            if Start < Text'Last and then Text (Start + 1) = '@' then
               return After_Prefixed (Text, Start + 2);
            else
               return After_Prefixed (Text, Start + 1);
            end if;
         when '#' =>
            if Start < Text'Last then
               case Text (Start + 1) is
                  when '(' =>
                     return After_List (Text, Start + 2);
                  when '\' =>

                     --  A character: the one after the backslash, even
                     --  a delimiter such as #\(, and then the rest of a
                     --  name such as #\space.

                     Next := Start + 2;
                     if Next > Text'Last then
                        raise Ends_Inside;
                     end if;
                     Next := Next + 1;
                     while Next <= Text'Last
                       and then not Is_Delimiter (Text (Next))
                     loop
                        Next := Next + 1;
                     end loop;
                     return Next;
                  when 'u' =>
                     if Start + 3 <= Text'Last
                       and then Text (Start + 1 .. Start + 3) = "u8("
                     then
                        return After_List (Text, Start + 4);
                     end if;
                  when others =>
                     null;
               end case;
            end if;
         when others =>
            null;
      end case;

      --  An identifier, a number, a boolean, or anything else that runs
      --  to a delimiter.

      while Next <= Text'Last and then not Is_Delimiter (Text (Next)) loop
         Next := Next + 1;
      end loop;
      return Next;
   end After_Datum;

   ----------------
   -- After_List --
   ----------------

   function After_List
     (Text  : String;
      Start : Positive)
      return Positive
   is
      Next : Positive := Start;
   begin
      loop
         Skip_Atmosphere (Text, Next);
         if Next > Text'Last then
            raise Ends_Inside;
         elsif Text (Next) in ')' | ']' then
            return Next + 1;
         end if;
         Next := After_Datum (Text, Next);
      end loop;
   end After_List;

   --------------------
   -- After_Prefixed --
   --------------------

   function After_Prefixed
     (Text  : String;
      Start : Positive)
      return Positive
   is
      Next : Positive := Start;
   begin
      Skip_Atmosphere (Text, Next);
      if Next > Text'Last then
         raise Ends_Inside;
      end if;
      return After_Datum (Text, Next);
   end After_Prefixed;

   ------------------
   -- After_Quoted --
   ------------------

   function After_Quoted
     (Text  : String;
      Start : Positive;
      Quote : Character)
      return Positive
   is
      Next : Positive := Start;
   begin
      while Next <= Text'Last loop
         if Text (Next) = '\' then
            Next := Next + 2;
         elsif Text (Next) = Quote then
            return Next + 1;
         else
            Next := Next + 1;
         end if;
      end loop;
      raise Ends_Inside;
   end After_Quoted;

   ---------------
   -- Next_Form --
   ---------------

   procedure Next_Form
     (Text  : String;
      From  : Positive;
      First : out Positive;
      Last  : out Natural;
      State : out Scan_State)
   is
      Next : Positive := From;
   begin
      First := From;
      Last := From - 1;
      State := Incomplete;

      Skip_Atmosphere (Text, Next);
      First := Next;
      if Next <= Text'Last then
         Last := After_Datum (Text, Next) - 1;
      else
         Last := First - 1;
      end if;
      State := Complete;
   exception
      when Ends_Inside =>
         null;
   end Next_Form;

   ---------------------
   -- Skip_Atmosphere --
   ---------------------

   procedure Skip_Atmosphere
     (Text : String;
      Next : in out Positive)
   is
   begin
      while Next <= Text'Last loop
         case Text (Next) is
            when ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF =>
               Next := Next + 1;
            when ';' =>
               while Next <= Text'Last and then Text (Next) /= ASCII.LF
               loop
                  Next := Next + 1;
               end loop;
            when '#' =>
               exit when Next = Text'Last;
               if Text (Next + 1) = '|' then

                  --  A block comment, which may have others inside it.

                  declare
                     Depth : Positive := 1;
                  begin
                     Next := Next + 2;
                     loop
                        if Next >= Text'Last then
                           raise Ends_Inside;
                        elsif Text (Next .. Next + 1) = "|#" then
                           Next := Next + 2;
                           exit when Depth = 1;
                           Depth := Depth - 1;
                        elsif Text (Next .. Next + 1) = "#|" then
                           Next := Next + 2;
                           Depth := Depth + 1;
                        else
                           Next := Next + 1;
                        end if;
                     end loop;
                  end;
               elsif Text (Next + 1) = ';' then

                  --  A datum comment, which comments out the datum
                  --  after it.

                  Next := After_Prefixed (Text, Next + 2);
               else
                  exit;
               end if;
            when others =>
               exit;
         end case;
      end loop;
   end Skip_Atmosphere;

end Scheme_Forms;
