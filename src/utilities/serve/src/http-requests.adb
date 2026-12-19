package body Http.Requests is

   CR : constant Character := Character'Val (13);
   LF : constant Character := Character'Val (10);
   HT : constant Character := Character'Val (9);

   function Equal_Ignoring_Case (Left, Right : String) return Boolean;
   --  Whether Left and Right are the same, with ASCII letters compared
   --  without regard to case, as field names are (RFC 9110, section 5.1).

   function Hex_Value (Ch : Character) return Natural
   is (case Ch is
          when '0' .. '9' => Character'Pos (Ch) - Character'Pos ('0'),
          when 'a' .. 'f' => Character'Pos (Ch) - Character'Pos ('a') + 10,
          when 'A' .. 'F' => Character'Pos (Ch) - Character'Pos ('A') + 10,
          when others     => 16);
   --  The value of the hex digit Ch, or 16 if it isn't one.

   function Is_Token (Ch : Character) return Boolean
   is (Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
         | '!' | '#' | '$' | '%' | '&' | ''' | '*' | '+' | '-' | '.'
         | '^' | '_' | '`' | '|' | '~');
   --  Whether Ch can be in a token, such as a method or a field name (RFC
   --  9110, section 5.6.2).

   function Is_Visible (Ch : Character) return Boolean
   is (Ch in '!' .. '~');

   function To_String (Data : Stream_Element_Array) return String;
   --  Data, an element to a character.

   function Trim (Text : String) return String;
   --  Text without the spaces and tabs at either end (RFC 9110, section
   --  5.6.3).

   -------------------------
   -- Equal_Ignoring_Case --
   -------------------------

   function Equal_Ignoring_Case (Left, Right : String) return Boolean is

      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);

   begin
      if Left'Length /= Right'Length then
         return False;
      end if;

      for I in 0 .. Left'Length - 1 loop
         if Lower (Left (Left'First + I)) /= Lower (Right (Right'First + I))
         then
            return False;
         end if;
      end loop;

      return True;
   end Equal_Ignoring_Case;

   -----------
   -- Image --
   -----------

   function Image (Failure : Failure_Kind) return String is
   begin
      case Failure is
         when None =>
            return "no failure";
         when Bad_Request_Line =>
            return "the request line can't be read";
         when Bad_Version =>
            return "the request isn't HTTP/1.0 or HTTP/1.1";
         when Bad_Target =>
            return "the request target isn't a path that serve takes";
         when Bad_Field =>
            return "a header field can't be read";
         when Has_Content =>
            return "the request has content, which serve doesn't take";
      end case;
   end Image;

   -----------
   -- Parse --
   -----------

   function Parse (Data : Stream_Element_Array) return Request is
      Text   : constant String := To_String (Data);
      Result : Request;

      procedure Field (Line : String);
      --  Take a field line, or the blank line that ends the head.

      procedure Request_Line (Line : String);
      --  Take the request line: a method, a space, the target, a space,
      --  and the version (RFC 9112, section 3).

      procedure Target (Item : String);
      --  Take the request target, which must be in origin form: a path
      --  that starts with "/", and a query, which is ignored (RFC 9112,
      --  section 3.2.1). The path is decoded, and checked segment by
      --  segment.

      -----------
      -- Field --
      -----------

      procedure Field (Line : String) is
         Colon : Natural := 0;
      begin
         if Line'Length = 0 then
            return;
         elsif Line (Line'First) = ' ' or else Line (Line'First) = HT then
            Result.Failure := Bad_Field;
            return;
         end if;

         for I in Line'Range loop
            if Line (I) = ':' then
               Colon := I;
               exit;
            end if;
         end loop;

         if Colon <= Line'First
           or else (for some Ch of Line (Line'First .. Colon - 1) =>
                      not Is_Token (Ch))
         then
            Result.Failure := Bad_Field;
            return;
         end if;

         declare
            Name  : constant String := Line (Line'First .. Colon - 1);
            Value : constant String := Trim (Line (Colon + 1 .. Line'Last));
         begin
            if Equal_Ignoring_Case (Name, "content-length") then
               if Value'Length = 0
                 or else (for some Ch of Value => Ch not in '0' .. '9')
               then
                  Result.Failure := Bad_Field;
               elsif (for some Ch of Value => Ch /= '0') then
                  Result.Failure := Has_Content;
               end if;
            elsif Equal_Ignoring_Case (Name, "transfer-encoding") then
               Result.Failure := Has_Content;
            end if;
         end;
      end Field;

      ------------------
      -- Request_Line --
      ------------------

      procedure Request_Line (Line : String) is
         First_Space  : Natural := 0;
         Second_Space : Natural := 0;
      begin
         for I in Line'Range loop
            if Line (I) = ' ' then
               if First_Space = 0 then
                  First_Space := I;
               elsif Second_Space = 0 then
                  Second_Space := I;
               else
                  Result.Failure := Bad_Request_Line;
                  return;
               end if;
            end if;
         end loop;

         if First_Space <= Line'First
           or else Second_Space <= First_Space + 1
           or else Second_Space = Line'Last
         then
            Result.Failure := Bad_Request_Line;
            return;
         end if;

         declare
            Method  : constant String :=
              Line (Line'First .. First_Space - 1);
            Version : constant String :=
              Line (Second_Space + 1 .. Line'Last);
         begin
            if (for some Ch of Method => not Is_Token (Ch)) then
               Result.Failure := Bad_Request_Line;
               return;
            elsif Version /= "HTTP/1.0" and then Version /= "HTTP/1.1" then
               Result.Failure :=
                 (if Version'Length > 5
                    and then Version (Version'First .. Version'First + 4)
                               = "HTTP/"
                  then Bad_Version
                  else Bad_Request_Line);
               return;
            end if;

            --  Methods are case-sensitive (RFC 9110, section 9.1).

            Result.Method :=
              (if Method = "GET" then Get
               elsif Method = "HEAD" then Head
               else Other);
         end;

         Target (Line (First_Space + 1 .. Second_Space - 1));
      end Request_Line;

      ------------
      -- Target --
      ------------

      procedure Target (Item : String) is
         Index         : Positive := Item'First;
         Segment_Start : Positive := 1;
         Last          : Natural := 0;

         function Bad_Segment return Boolean;
         --  Whether the segment that starts at Segment_Start in
         --  Result.Path, and ends at Last, is empty, "." or "..".

         -----------------
         -- Bad_Segment --
         -----------------

         function Bad_Segment return Boolean is
            Segment : constant String :=
              Result.Path (Segment_Start .. Last);
         begin
            return Segment = "" or else Segment = "." or else Segment = "..";
         end Bad_Segment;

      begin
         if Item'Length = 0 or else Item (Item'First) /= '/' then
            Result.Failure := Bad_Target;
            return;
         end if;

         while Index <= Item'Last and then Item (Index) /= '?' loop
            declare
               Ch : Character := Item (Index);
            begin
               if not Is_Visible (Ch) or else Ch = '#' then
                  Result.Failure := Bad_Target;
                  return;
               elsif Ch = '%' then
                  if Index + 2 > Item'Last
                    or else Hex_Value (Item (Index + 1)) > 15
                    or else Hex_Value (Item (Index + 2)) > 15
                  then
                     Result.Failure := Bad_Target;
                     return;
                  end if;
                  Ch := Character'Val (Hex_Value (Item (Index + 1)) * 16
                                       + Hex_Value (Item (Index + 2)));
                  Index := Index + 2;

                  --  An escaped "/" would be a name with a "/" in it, and
                  --  an escaped control character a name that can't be
                  --  shown.

                  if Ch = '/' or else Ch < ' ' or else Ch = Character'Val (127)
                  then
                     Result.Failure := Bad_Target;
                     return;
                  end if;
               end if;

               if Last = Max_Path_Length then
                  Result.Failure := Bad_Target;
                  return;
               end if;

               --  An escaped "/" was refused, so a "/" here ends a segment.
               --  The first starts the path, and ends no segment.

               if Ch = '/' and then Last > 0 and then Bad_Segment then
                  Result.Failure := Bad_Target;
                  return;
               end if;

               Last := Last + 1;
               Result.Path (Last) := Ch;
               if Ch = '/' then
                  Segment_Start := Last + 1;
               end if;
               Index := Index + 1;
            end;
         end loop;

         --  The last segment can be empty, for a directory's index, but
         --  not "." or "..".

         if Last >= Segment_Start
           and then Result.Path (Segment_Start .. Last) in "." | ".."
         then
            Result.Failure := Bad_Target;
            return;
         end if;

         Result.Path_Last := Last;
      end Target;

      Start : Positive := Text'First;
      First : Boolean := True;

   begin
      for I in Text'Range loop
         exit when Result.Failure /= None;

         if Text (I) = LF then
            declare
               Last : constant Natural :=
                 (if I > Start and then Text (I - 1) = CR
                  then I - 2
                  else I - 1);
               Line : constant String := Text (Start .. Last);
            begin
               if First then
                  Request_Line (Line);
                  First := False;
               else
                  Field (Line);
               end if;
            end;
            Start := I + 1;
         end if;
      end loop;

      if First and then Result.Failure = None then
         Result.Failure := Bad_Request_Line;
      end if;

      if Result.Failure /= None then
         Result.Path_Last := 0;
      end if;

      return Result;
   end Parse;

   ---------------
   -- To_String --
   ---------------

   function To_String (Data : Stream_Element_Array) return String is
      Result : String (1 .. Data'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           Character'Val (Data (Data'First + Stream_Element_Offset (I - 1)));
      end loop;
      return Result;
   end To_String;

   ----------
   -- Trim --
   ----------

   function Trim (Text : String) return String is
      First : Positive := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then Text (First) in ' ' | HT loop
         First := First + 1;
      end loop;
      while Last >= First and then Text (Last) in ' ' | HT loop
         Last := Last - 1;
      end loop;
      return Text (First .. Last);
   end Trim;

end Http.Requests;
