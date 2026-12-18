package body Petal.Completion_Words is

   ---------------
   -- Find_Word --
   ---------------

   function Find_Word
     (Line   : String;
      Cursor : Natural)
      return Completion_Word
   is
      Last   : constant Natural :=
                 Line'First + Natural'Min (Cursor, Line'Length) - 1;
      Text   : String renames Line (Line'First .. Last);
      First  : Positive := Text'First;
      Result : Completion_Word;
      Quotes : Natural := 0;

      Words : Petal.Command_Lines.Word_Array;
      Count : Natural;
      Stage : Positive := 1;
      --  The first word of the command that the word is in.

      function Word (Index : Positive) return String
      is (Text (Words (Index).First .. Words (Index).Last));

      function Offset (Index : Positive) return Natural
      is (Index - Line'First);

   begin
      for Ch of Text loop
         if Ch = '"' then
            Quotes := Quotes + 1;
         end if;
      end loop;

      if Quotes mod 2 = 1 then
         return Result;
      end if;

      for I in reverse Text'Range loop
         if Text (I) = ' ' or else Text (I) = '|' then
            First := I + 1;
            exit;
         end if;
      end loop;

      declare
         Current : String renames Text (First .. Text'Last);
      begin
         for Ch of Current loop
            if Ch = '"' then
               return Result;
            end if;
         end loop;

         if Current'Length > 0
           and then (Current (Current'First) = '&'
                     or else (Current (Current'First) = '-'
                              and then (Current'Length = 1
                                        or else Current (Current'First + 1)
                                                  /= '-')))
         then
            return Result;
         end if;

         Petal.Command_Lines.Split
           (Text (Text'First .. First - 1), Words, Count);

         for I in 1 .. Count loop
            if Petal.Command_Lines.Is_Pipe (Text, Words (I)) then
               Stage := I + 1;
            end if;
         end loop;

         --  The command's name, which the prefixes "sudo CATEGORIES" and
         --  "toolbar END WIDTH" go before, in either order (ADR 0058,
         --  section 7). In_Prefix is True if this word is one of a
         --  prefix's.

         declare
            Name_At   : Positive := Stage;
            In_Prefix : Boolean := False;
         begin
            for Prefix in 1 .. 2 loop
               exit when Name_At > Count;
               if Word (Name_At) = "sudo" then
                  In_Prefix := Name_At + 1 > Count;
                  Name_At := Name_At + 2;
               elsif Word (Name_At) = "toolbar" then
                  In_Prefix := Name_At + 2 > Count;
                  Name_At := Name_At + 3;
               else
                  exit;
               end if;
               exit when In_Prefix;
            end loop;

            Result.Start := Offset (First);
            Result.Prefix := (First, Current'Last);

            if In_Prefix then
               Result.Kind := No_Word;

            elsif Name_At = Count + 1 then
               Result.Kind := Command_Word;

            elsif Word (Count) /= ">" and then Word (Count) /= ">>"
              and then Current'Length >= 2
              and then Current (Current'First .. Current'First + 1) = "--"
            then
               Result.Kind := Option_Word;
               Result.Start := Offset (First + 2);
               Result.Prefix := (First + 2, Current'Last);
               Result.Command := Words (Name_At);

            else
               declare
                  Slash : Natural := 0;
               begin
                  for I in reverse Current'Range loop
                     if Current (I) = '/' then
                        Slash := I;
                        exit;
                     end if;
                  end loop;

                  if Current'Length >= 2
                    and then Current (Current'First .. Current'First + 1)
                               = "//"
                    and then Slash < Current'First + 2
                  then
                     Result.Kind := Root_Word;
                     Result.Start := Offset (First + 2);
                     Result.Prefix := (First + 2, Current'Last);
                  else
                     Result.Kind := Path_Word;
                     if Slash > 0 then
                        Result.Start := Offset (Slash + 1);
                        Result.Prefix := (Slash + 1, Current'Last);
                        Result.Directory := (First, Slash);
                     end if;
                  end if;
               end;
            end if;
         end;
      end;

      return Result;
   end Find_Word;

end Petal.Completion_Words;
