package body Http.Messages is

   CR : constant Character := Character'Val (13);
   LF : constant Character := Character'Val (10);
   HT : constant Character := Character'Val (9);

   function Equal_Ignoring_Case (Left, Right : String) return Boolean;
   --  Whether Left and Right are the same, with ASCII letters compared
   --  without regard to case, as field names are (RFC 9110, section 5.1).

   function Is_Digit (Ch : Character) return Boolean
   is (Ch in '0' .. '9');

   function Is_Token (Ch : Character) return Boolean
   is (Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
         | '!' | '#' | '$' | '%' | '&' | ''' | '*' | '+' | '-' | '.'
         | '^' | '_' | '`' | '|' | '~');
   --  Whether Ch can be in a token, such as a field name (RFC 9110,
   --  section 5.6.2).

   function Is_Visible (Ch : Character) return Boolean
   is (Ch in '!' .. '~');

   function To_String (Data : Stream_Element_Array) return String;
   --  Data, an element to a character.

   function Trim (Text : String) return String;
   --  Text without the spaces and tabs at either end (RFC 9110, section
   --  5.6.3).

   ----------------
   -- Chunk_Head --
   ----------------

   function Chunk_Head (Length : Stream_Element_Count) return String is
      Hex    : constant String := "0123456789ABCDEF";
      Text   : String (1 .. 16);
      First  : Positive := Text'Last + 1;
      Rest   : Stream_Element_Count := Length;
   begin
      while Rest > 0 loop
         First := First - 1;
         Text (First) := Hex (Natural (Rest mod 16) + 1);
         Rest := Rest / 16;
      end loop;
      return Text (First .. Text'Last) & CR & LF;
   end Chunk_Head;

   --------------------
   -- Delete_Request --
   --------------------

   function Delete_Request (Host : String; Target : String) return String is
      CRLF : constant String := CR & LF;
   begin
      return "DELETE " & Target & " HTTP/1.1" & CRLF
        & "Host: " & Host & CRLF
        & "Connection: close" & CRLF
        & CRLF;
   end Delete_Request;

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

   --------------
   -- Head_End --
   --------------

   function Head_End
     (Data : Stream_Element_Array)
      return Stream_Element_Offset
   is
   begin
      for I in Data'Range loop
         if Data (I) = 10 then
            if I > Data'First and then Data (I - 1) = 10 then
               return I;
            elsif I > Data'First + 1
              and then Data (I - 1) = 13
              and then Data (I - 2) = 10
            then
               return I;
            end if;
         end if;
      end loop;

      return Data'First - 1;
   end Head_End;

   -----------
   -- Image --
   -----------

   function Image (Failure : Failure_Kind) return String is
   begin
      case Failure is
         when None =>
            return "no failure";
         when Bad_Status_Line =>
            return "the status line can't be read";
         when Bad_Version =>
            return "the response isn't HTTP/1.0 or HTTP/1.1";
         when Bad_Field =>
            return "a header field can't be read";
         when Bad_Length =>
            return "the Content-Length can't be read";
         when Unknown_Encoding =>
            return "the response has a transfer encoding that http_reader"
              & " can't decode";
      end case;
   end Image;

   ----------------
   -- Parse_Head --
   ----------------

   function Parse_Head (Data : Stream_Element_Array) return Head is
      Text   : constant String := To_String (Data);
      Result : Head;

      procedure Field (Line : String);
      --  Take a field line, or the blank line that ends the head.

      procedure Status_Line (Line : String);
      --  Take the status line: HTTP/1.x, a space, three digits, and the
      --  reason, after a space, which can be empty or missing.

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
            Count : Stream_Element_Count := 0;
         begin
            if Equal_Ignoring_Case (Name, "content-length") then
               if Value'Length = 0
                 or else Value'Length > 15
                 or else (for some Ch of Value => not Is_Digit (Ch))
               then
                  Result.Failure := Bad_Length;
                  return;
               end if;

               for Ch of Value loop
                  Count := Count * 10
                    + Stream_Element_Count
                        (Character'Pos (Ch) - Character'Pos ('0'));
               end loop;

               if Result.Has_Length and then Result.Length /= Count then
                  Result.Failure := Bad_Length;
               else
                  Result.Has_Length := True;
                  Result.Length := Count;
               end if;

            elsif Equal_Ignoring_Case (Name, "transfer-encoding")
              and then not Equal_Ignoring_Case (Value, "identity")
            then
               Result.Failure := Unknown_Encoding;
            end if;
         end;
      end Field;

      -----------------
      -- Status_Line --
      -----------------

      procedure Status_Line (Line : String) is
         F : constant Positive := Line'First;
      begin
         if Line'Length >= 5 and then Line (F .. F + 4) = "HTTP/"
           and then (Line'Length < 8
                     or else Line (F + 5 .. F + 6) /= "1."
                     or else Line (F + 7) not in '0' | '1')
         then
            Result.Failure := Bad_Version;
         elsif Line'Length < 12
           or else Line (F .. F + 4) /= "HTTP/"
           or else Line (F + 8) /= ' '
           or else Line (F + 9) not in '1' .. '5'
           or else not Is_Digit (Line (F + 10))
           or else not Is_Digit (Line (F + 11))
           or else (Line'Length > 12 and then Line (F + 12) /= ' ')
         then
            Result.Failure := Bad_Status_Line;
         else
            Result.Status :=
              (Character'Pos (Line (F + 9)) - Character'Pos ('0')) * 100
              + (Character'Pos (Line (F + 10)) - Character'Pos ('0')) * 10
              + (Character'Pos (Line (F + 11)) - Character'Pos ('0'));
         end if;
      end Status_Line;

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
                  Status_Line (Line);
                  First := False;
               else
                  Field (Line);
               end if;
            end;
            Start := I + 1;
         end if;
      end loop;

      if First and then Result.Failure = None then
         Result.Failure := Bad_Status_Line;
      end if;

      return Result;
   end Parse_Head;

   -----------------
   -- Put_Request --
   -----------------

   function Put_Request (Host : String; Target : String) return String is
      CRLF : constant String := CR & LF;
   begin
      return "PUT " & Target & " HTTP/1.1" & CRLF
        & "Host: " & Host & CRLF
        & "Transfer-Encoding: chunked" & CRLF
        & "Content-Type: application/octet-stream" & CRLF
        & "Connection: close" & CRLF
        & CRLF;
   end Put_Request;

   -------------
   -- Request --
   -------------

   function Request (Host : String; Target : String) return String is
      CRLF : constant String := CR & LF;
   begin
      return "GET " & Target & " HTTP/1.1" & CRLF
        & "Host: " & Host & CRLF
        & "Connection: close" & CRLF
        & CRLF;
   end Request;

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

   ----------------
   -- Valid_Host --
   ----------------

   function Valid_Host (Host : String) return Boolean is
   begin
      return Host'Length > 0
        and then (for all Ch of Host =>
                    Is_Visible (Ch) and then Ch not in '/' | '?' | '#' | '@');
   end Valid_Host;

   ------------------
   -- Valid_Target --
   ------------------

   function Valid_Target (Target : String) return Boolean is
   begin
      return Target'Length > 0
        and then Target (Target'First) = '/'
        and then (for all Ch of Target => Is_Visible (Ch) and then Ch /= '#');
   end Valid_Target;

end Http.Messages;
