package body Rose.Launch_Manifests.Bindings is

   type Line is
      record
         Valid : Boolean := False;
         Kind  : Entry_Kind := Cap_Entry;
         First : Positive := 1;
         Last  : Natural := 0;
         --  The name.
         Next  : Positive := 1;
         --  The start of the next line.
      end record;

   function Read_Line
     (Manifest : String;
      Start    : Positive)
      return Line;
   --  The line of Manifest that starts at Start, which is in Manifest'Range.
   --  It isn't Valid if it is not "<kind> <name>", where the name is not
   --  empty and has no spaces.

   function Line_Name
     (Manifest : String;
      Number   : Positive)
      return String;
   --  The name in line Number of Manifest.

   function Line_Text
     (Manifest : String;
      Number   : Positive)
      return String;
   --  The start of line Number of Manifest, as written, with each
   --  character that isn't a graphic one written as '?'.

   function To_Lower (Item : Character) return Character
   is (if Item in 'A' .. 'Z'
       then Character'Val (Character'Pos (Item) + 32)
       else Item);

   ---------
   -- Add --
   ---------

   procedure Add
     (Declared : in out Declarations;
      Kind     : Entry_Kind;
      Name     : String;
      Required : Boolean := False)
   is
      Last : constant Natural := Declared.Length + Name'Length;
   begin
      if Declared.Count = Max_Entries or else Last > Max_Text then
         raise Constraint_Error with "too many launch declarations";
      end if;
      Declared.Text (Declared.Length + 1 .. Last) := Name;
      Declared.Count := Declared.Count + 1;
      Declared.Entries (Declared.Count) :=
        (Kind     => Kind,
         Name     => (Declared.Length + 1, Last),
         Required => Required);
      Declared.Length := Last;
   end Add;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Declared   : Declarations;
      Manifest   : String;
      Cap_Count  : Natural;
      Words      : Word_Values;
      Word_Count : Natural;
      Item_Count : Natural;
      Result     : out Binding)
   is
      Caps_Sent  : constant Natural := Natural'Min (Cap_Count, Max_Caps);
      Words_Sent : constant Natural := Natural'Min (Word_Count, Max_Words);
      Caps       : Natural := 0;
      Word       : Natural := 0;
      Items      : Natural := 1;
      --  The caps, the words and the items that the lines so far name. The
      --  manifest itself is item 1.
      Starts     : array (1 .. Max_Entries) of Positive;
      Lines      : Natural := 0;
      Start      : Positive := Manifest'First;

      procedure Fail
        (Status  : Bind_Status;
         Problem : Natural := 0);

      procedure Bad (Reason : Bad_Reason);
      --  Fail with Bad_Manifest at the line after the last one taken.

      ---------
      -- Bad --
      ---------

      procedure Bad (Reason : Bad_Reason) is
      begin
         Result.Status := Bad_Manifest;
         Result.Problem := Lines + 1;
         Result.Reason := Reason;
      end Bad;

      ----------
      -- Fail --
      ----------

      procedure Fail
        (Status  : Bind_Status;
         Problem : Natural := 0)
      is
      begin
         Result.Status := Status;
         Result.Problem := Problem;
      end Fail;

   begin
      Result := (others => <>);

      while Start <= Manifest'Last loop
         declare
            Current : constant Line := Read_Line (Manifest, Start);
            Name    : String renames Manifest (Current.First .. Current.Last);
            Found   : Natural := 0;
            Place   : Sent_Place := (Sent => True, others => 0);
         begin
            if not Current.Valid then
               Bad (Not_A_Line);
               return;
            elsif Lines = Max_Entries then
               Bad (Too_Many_Lines);
               return;
            end if;
            Starts (Lines + 1) := Start;

            for Earlier in 1 .. Lines loop
               declare
                  Other : constant Line :=
                    Read_Line (Manifest, Starts (Earlier));
               begin
                  if Same_Name (Manifest (Other.First .. Other.Last), Name)
                  then
                     Fail (Repeated_Name, Lines + 1);
                     return;
                  end if;
               end;
            end loop;

            case Current.Kind is
               when Cap_Entry =>
                  if Caps >= Caps_Sent then
                     Bad (Too_Few_Caps);
                     return;
                  end if;
                  Place.Index := Caps;
                  Caps := Caps + 1;

               when Word_Entry =>
                  if Word >= Words_Sent then
                     Bad (Too_Few_Words);
                     return;
                  end if;
                  Place.Index := Word;
                  Word := Word + 1;

               when String_Entry =>
                  if Items >= Item_Count then
                     Bad (Too_Few_Items);
                     return;
                  end if;
                  Items := Items + 1;
                  Place.Index := Items;

               when List_Entry =>
                  if Word >= Words_Sent then
                     Bad (Too_Few_Words);
                     return;
                  elsif Words (Word) > Item_Count - Items then
                     Bad (Too_Few_Items);
                     return;
                  end if;
                  Place.Word := Word;
                  Place.Count := Words (Word);
                  Place.Index := Items + 1;
                  Word := Word + 1;
                  Items := Items + Place.Count;
            end case;

            for Index in 1 .. Declared.Count loop
               if Same_Name (Name, Bindings.Name (Declared, Index)) then
                  Found := Index;
                  exit;
               end if;
            end loop;

            if Found = 0 then
               if Current.Kind = Cap_Entry then
                  Result.Unknown_Caps (Place.Index) := True;
               end if;
            elsif Declared.Entries (Found).Kind /= Current.Kind then
               Fail (Wrong_Kind, Found);
               return;
            else
               Result.Places (Found) := Place;
            end if;

            Lines := Lines + 1;
            Start := Current.Next;
         end;
      end loop;

      for Index in 1 .. Declared.Count loop
         if Declared.Entries (Index).Required
           and then not Result.Places (Index).Sent
         then
            Fail (Missing_Argument, Index);
            return;
         end if;
      end loop;
   end Bind;

   -----------
   -- Clear --
   -----------

   procedure Clear (Declared : in out Declarations) is
   begin
      Declared.Length := 0;
      Declared.Count := 0;
   end Clear;

   -----------
   -- Count --
   -----------

   function Count (Declared : Declarations) return Natural
   is (Declared.Count);

   ----------
   -- Kind --
   ----------

   function Kind
     (Declared : Declarations;
      Index    : Positive)
      return Entry_Kind
   is (Declared.Entries (Index).Kind);

   ---------------
   -- Line_Name --
   ---------------

   function Line_Name
     (Manifest : String;
      Number   : Positive)
      return String
   is
      Start : Positive := Manifest'First;
   begin
      for Index in 1 .. Number loop
         if Start > Manifest'Last then
            return "";
         end if;
         declare
            Current : constant Line := Read_Line (Manifest, Start);
         begin
            if Index = Number then
               return Manifest (Current.First .. Current.Last);
            end if;
            Start := Current.Next;
         end;
      end loop;
      return "";
   end Line_Name;

   ---------------
   -- Line_Text --
   ---------------

   function Line_Text
     (Manifest : String;
      Number   : Positive)
      return String
   is
      Max_Length : constant := 40;
      Start      : Positive := Manifest'First;
      Finish     : Natural;
      Line       : Positive := 1;
   begin
      while Line < Number and then Start <= Manifest'Last loop
         if Manifest (Start) = Character'Val (10) then
            Line := Line + 1;
         end if;
         Start := Start + 1;
      end loop;

      Finish := Start;
      while Finish <= Manifest'Last
        and then Manifest (Finish) /= Character'Val (10)
        and then Finish - Start < Max_Length
      loop
         Finish := Finish + 1;
      end loop;

      declare
         Result : String (1 .. Finish - Start);
      begin
         for I in Result'Range loop
            Result (I) :=
              (if Manifest (Start + I - 1) in ' ' .. '~'
               then Manifest (Start + I - 1)
               else '?');
         end loop;
         return Result;
      end;
   end Line_Text;

   -------------
   -- Message --
   -------------

   function Message
     (Declared : Declarations;
      Manifest : String;
      Result   : Binding)
      return String
   is
   begin
      case Result.Status is
         when Bound =>
            return "";
         when Bad_Manifest =>
            declare
               Line_Image : constant String :=
                 Natural'Image (Result.Problem);
            begin
               return "the launch call's manifest is wrong at line"
                 & Line_Image
                 & (case Result.Reason is
                       when Not_A_Line     =>
                         ": """ & Line_Text (Manifest, Result.Problem)
                         & """",
                       when Too_Many_Lines => ": too many names",
                       when Too_Few_Caps   =>
                         " (" & Line_Name (Manifest, Result.Problem)
                         & "): more caps than the call sent",
                       when Too_Few_Words  =>
                         " (" & Line_Name (Manifest, Result.Problem)
                         & "): more words than the call sent",
                       when Too_Few_Items  =>
                         " (" & Line_Name (Manifest, Result.Problem)
                         & "): more strings than the call sent");
            end;
         when Repeated_Name =>
            return Line_Name (Manifest, Result.Problem) & " is given twice";
         when Wrong_Kind =>
            return Name (Declared, Result.Problem)
              & " is given as the wrong kind of value";
         when Missing_Argument =>
            return "missing argument " & Name (Declared, Result.Problem);
      end case;
   end Message;

   ----------
   -- Name --
   ----------

   function Name
     (Declared : Declarations;
      Index    : Positive)
      return String
   is (Declared.Text (Declared.Entries (Index).Name.First
                      .. Declared.Entries (Index).Name.Last));

   ---------------
   -- Read_Line --
   ---------------

   function Read_Line
     (Manifest : String;
      Start    : Positive)
      return Line
   is
      Result : Line;
      Finish : Natural := Start;
   begin
      while Finish <= Manifest'Last
        and then Manifest (Finish) /= Character'Val (10)
      loop
         Finish := Finish + 1;
      end loop;
      Result.Next := Finish + 1;

      --  The line is Start .. Finish - 1: a letter, a space and the name.

      if Finish - Start < 3 or else Manifest (Start + 1) /= ' ' then
         return Result;
      end if;

      case Manifest (Start) is
         when 'c' => Result.Kind := Cap_Entry;
         when 'w' => Result.Kind := Word_Entry;
         when 's' => Result.Kind := String_Entry;
         when 'l' => Result.Kind := List_Entry;
         when others => return Result;
      end case;

      Result.First := Start + 2;
      Result.Last := Finish - 1;
      for Ch of Manifest (Result.First .. Result.Last) loop
         if Ch = ' ' then
            return Result;
         end if;
      end loop;
      Result.Valid := True;
      return Result;
   end Read_Line;

   ---------------
   -- Same_Name --
   ---------------

   function Same_Name (Left, Right : String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for Index in 0 .. Left'Length - 1 loop
         if To_Lower (Left (Left'First + Index))
           /= To_Lower (Right (Right'First + Index))
         then
            return False;
         end if;
      end loop;
      return True;
   end Same_Name;

   ----------
   -- Text --
   ----------

   function Text (Manifest : Writer) return String
   is (Manifest.Text (1 .. Manifest.Length));

end Rose.Launch_Manifests.Bindings;
