package body Http.URLs is

   -----------
   -- Image --
   -----------

   function Image (Failure : Failure_Kind) return String is
   begin
      case Failure is
         when None =>
            return "no failure";
         when Not_Http =>
            return "not an http or https URL";
         when Has_User_Info =>
            return "a user name in a URL is never sent";
         when Bad_Host =>
            return "no host";
         when Bad_Port =>
            return "the port isn't from 1 to 65535";
         when Bad_Path =>
            return "the path has a space or a control character";
      end case;
   end Image;

   -----------
   -- Parse --
   -----------

   function Parse (Reference : String) return URL is

      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);

      function Starts_With (Prefix : String) return Boolean
      is (Reference'Length >= Prefix'Length
          and then (for all I in Prefix'Range =>
                      Lower (Reference (Reference'First + I - Prefix'First))
                      = Prefix (I)));

      Plain  : constant String := "http://";
      Secure : constant String := "https://";
      Result : URL;
      Next   : Positive;
      Ends   : Natural;
   begin
      if Starts_With (Plain) then
         Next := Reference'First + Plain'Length;
      elsif Starts_With (Secure) then
         Result.Secure := True;
         Result.Port := Default_Port (Secure => True);
         Next := Reference'First + Secure'Length;
      else
         Result.Failure := Not_Http;
         return Result;
      end if;

      --  The authority runs to the first "/", "?" or "#".

      Ends := Next - 1;
      while Ends < Reference'Last
        and then Reference (Ends + 1) not in '/' | '?' | '#'
      loop
         Ends := Ends + 1;
      end loop;

      if (for some Ch of Reference (Next .. Ends) => Ch = '@') then
         Result.Failure := Has_User_Info;
         return Result;
      end if;

      Result.Host_First := Next;
      Result.Host_Last := Next - 1;
      while Result.Host_Last < Ends
        and then Reference (Result.Host_Last + 1) /= ':'
      loop
         Result.Host_Last := Result.Host_Last + 1;
      end loop;
      Result.Auth_Last := Ends;

      if Result.Host_Last < Result.Host_First
        or else (for some Ch of
                   Reference (Result.Host_First .. Result.Host_Last) =>
                     Ch not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                                | '-' | '.')
      then
         Result.Failure := Bad_Host;
         return Result;
      end if;

      --  A port, after a ":". An empty one is the default (RFC 3986,
      --  section 3.2.3).

      if Result.Host_Last < Ends then
         declare
            Digits_Text : constant String :=
              Reference (Result.Host_Last + 2 .. Ends);
            Value       : Natural := 0;
         begin
            if Digits_Text'Length > 5
              or else (for some Ch of Digits_Text => Ch not in '0' .. '9')
            then
               Result.Failure := Bad_Port;
               return Result;
            end if;

            if Digits_Text'Length = 0 then
               Result.Auth_Last := Result.Host_Last;
            else
               for Ch of Digits_Text loop
                  Value :=
                    Value * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
               end loop;

               if Value not in 1 .. 65_535 then
                  Result.Failure := Bad_Port;
                  return Result;
               end if;

               Result.Port := Value;
            end if;
         end;
      end if;

      --  The path and the query run to the fragment, if there is one.

      Result.Path_First := Ends + 1;
      Result.Path_Last := Ends;
      while Result.Path_Last < Reference'Last
        and then Reference (Result.Path_Last + 1) /= '#'
      loop
         Result.Path_Last := Result.Path_Last + 1;
      end loop;

      if (for some Ch of Reference (Result.Path_First .. Result.Path_Last) =>
            Ch not in '!' .. '~')
      then
         Result.Failure := Bad_Path;
      end if;

      return Result;
   end Parse;

end Http.URLs;
