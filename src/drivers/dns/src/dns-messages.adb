package body DNS.Messages is

   use Interfaces;
   use type Octet;

   Type_A     : constant := 1;
   Type_CNAME : constant := 5;
   Class_IN   : constant := 1;

   Flag_Response  : constant := 16#8000#;
   Flag_Truncated : constant := 16#0200#;
   Flag_Recursion : constant := 16#0100#;
   Opcode_Mask    : constant := 16#7800#;
   Rcode_Mask     : constant := 16#000F#;

   Rcode_Name_Error : constant := 3;

   function Same (Left, Right : Name_Text) return Boolean;
   --  True if Left and Right are the same name.

   -----------
   -- Parse --
   -----------

   function Parse
     (Data : Octets;
      Id   : Unsigned_16;
      Name : Name_Text)
      return Answer
   is
      First    : constant Index := Data'First;
      Flags    : Unsigned_16;
      Rcode    : Unsigned_16;
      Question : Name_Text;
      Answers  : Natural;
      Start    : Index;
      Valid    : Boolean;
      Current  : Name_Text := Name;
      Least    : Unsigned_32 := Unsigned_32'Last;
   begin
      if Data'Length < Header_Size then
         return (Kind => Malformed, others => <>);
      end if;

      Flags := Net.Get_16 (Data, First + 2);
      if (Flags and Flag_Response) = 0 or else (Flags and Opcode_Mask) /= 0
      then
         return (Kind => Malformed, others => <>);
      elsif Net.Get_16 (Data, First) /= Id then
         return (Kind => Other_Query, others => <>);
      end if;

      Rcode := Flags and Rcode_Mask;

      --  A server may leave the question out of an error, which it can
      --  only have sent to this query.

      if Net.Get_16 (Data, First + 4) = 0 and then Rcode /= 0 then
         return (Kind => (if Rcode = Rcode_Name_Error
                          then No_Such_Name else Server_Failure),
                 others => <>);
      elsif Net.Get_16 (Data, First + 4) /= 1 then
         return (Kind => Malformed, others => <>);
      end if;

      Answers := Natural (Net.Get_16 (Data, First + 6));

      Read_Name (Data, First + Header_Size, Question, Start, Valid);
      if not Valid or else Start > Data'Last - 3 then
         return (Kind => Malformed, others => <>);
      elsif not Same (Question, Name)
        or else Net.Get_16 (Data, Start) /= Type_A
        or else Net.Get_16 (Data, Start + 2) /= Class_IN
      then
         return (Kind => Other_Query, others => <>);
      end if;

      if Rcode = Rcode_Name_Error then
         return (Kind => No_Such_Name, others => <>);
      elsif Rcode /= 0 or else (Flags and Flag_Truncated) /= 0 then
         return (Kind => Server_Failure, others => <>);
      end if;

      Start := Start + 4;

      --  Look for Current's address, or its alias, which becomes Current.
      --  Each pass reads every record, so the order of the records doesn't
      --  matter.

      for Pass in 0 .. Max_Aliases loop
         declare
            Position : Index := Start;
            Followed  : Boolean := False;
         begin
            for Record_Index in 1 .. Answers loop
               declare
                  Owner  : Name_Text;
                  After  : Index;
                  Kind   : Unsigned_16;
                  Class  : Unsigned_16;
                  TTL    : Unsigned_32;
                  Length : Index;
               begin
                  Read_Name (Data, Position, Owner, After, Valid);
                  if not Valid or else After > Data'Last - 9 then
                     return (Kind => Malformed, others => <>);
                  end if;

                  Kind := Net.Get_16 (Data, After);
                  Class := Net.Get_16 (Data, After + 2);
                  TTL := Net.Get_32 (Data, After + 4);
                  Length := Index (Net.Get_16 (Data, After + 8));
                  Position := After + 10;

                  if Length > Data'Last - Position + 1 then
                     return (Kind => Malformed, others => <>);
                  end if;

                  --  A time to live with its top bit set is read as 0
                  --  (RFC 2181, 8).

                  if TTL >= 2 ** 31 then
                     TTL := 0;
                  end if;

                  if not Followed
                    and then Class = Class_IN
                    and then Same (Owner, Current)
                  then
                     if Kind = Type_A and then Length = 4 then
                        return (Kind    => Address,
                                Address => Net.Get_IPv4 (Data, Position),
                                TTL     => Unsigned_32'Min (Least, TTL));
                     elsif Kind = Type_CNAME and then Pass < Max_Aliases
                     then
                        declare
                           Target : Name_Text;
                           Ignore : Index;
                        begin
                           Read_Name (Data, Position, Target, Ignore, Valid);
                           if not Valid then
                              return (Kind => Malformed, others => <>);
                           end if;
                           Current := Target;
                           Least := Unsigned_32'Min (Least, TTL);
                           Followed := True;
                        end;
                     end if;
                  end if;

                  Position := Position + Length;
               end;
            end loop;

            exit when not Followed;
         end;
      end loop;

      return (Kind => No_Address, others => <>);
   end Parse;

   ---------------
   -- Put_Query --
   ---------------

   procedure Put_Query
     (Data : out Octets;
      Id   : Unsigned_16;
      Name : Name_Text)
   is
      First    : constant Index := Data'First;
      Position : Index := First + Header_Size;
      Label    : Index := Position;
      --  Where the length of the label being written goes.
   begin
      Data := (others => 0);
      Net.Put_16 (Data, First, Id);
      Net.Put_16 (Data, First + 2, Flag_Recursion);
      Net.Put_16 (Data, First + 4, 1);

      for I in 1 .. Name.Length loop
         if Name.Text (I) = '.' then
            Data (Label) := Octet (Position - Label);
            Label := Position + 1;
         else
            Data (Position + 1) := Character'Pos (Name.Text (I));
         end if;
         Position := Position + 1;
      end loop;

      Data (Label) := Octet (Position - Label);
      Data (Position + 1) := 0;
      Net.Put_16 (Data, Position + 2, Type_A);
      Net.Put_16 (Data, Position + 4, Class_IN);
   end Put_Query;

   ---------------
   -- Read_Name --
   ---------------

   procedure Read_Name
     (Data     : Octets;
      At_Index : Index;
      Name     : out Name_Text;
      Next     : out Index;
      Valid    : out Boolean)
   is
      Position : Index := At_Index;
      Pointers : Natural := 0;
   begin
      Name := (others => <>);
      Next := At_Index;
      Valid := False;

      loop
         if Position < Data'First or else Position > Data'Last then
            return;
         end if;

         declare
            Length : constant Octet := Data (Position);
         begin
            if Length = 0 then
               if Pointers = 0 then
                  Next := Position + 1;
               end if;
               exit;
            elsif Length >= 16#C0# then
               if Position = Data'Last or else Pointers = Max_Pointers then
                  return;
               end if;
               if Pointers = 0 then
                  Next := Position + 2;
               end if;
               Pointers := Pointers + 1;
               Position := Data'First
                 + Index (Length and 16#3F#) * 256
                 + Index (Data (Position + 1));
            elsif Length >= 16#40# then
               return;
            else
               if Index (Length) > Data'Last - Position
                 or else Name.Length + Natural (Length)
                   + (if Name.Length = 0 then 0 else 1) > Max_Name_Length
               then
                  return;
               end if;

               if Name.Length > 0 then
                  Name.Length := Name.Length + 1;
                  Name.Text (Name.Length) := '.';
               end if;

               for I in Position + 1 .. Position + Index (Length) loop
                  declare
                     Ch : constant Character := Character'Val (Data (I));
                  begin
                     if Ch = '.' then
                        Name := (others => <>);
                        return;
                     end if;
                     Name.Length := Name.Length + 1;
                     Name.Text (Name.Length) :=
                       (if Ch in 'A' .. 'Z'
                        then Character'Val (Character'Pos (Ch) + 32)
                        else Ch);
                  end;
               end loop;

               Position := Position + Index (Length) + 1;
            end if;
         end;
      end loop;

      Valid := True;
   end Read_Name;

   ----------
   -- Same --
   ----------

   function Same (Left, Right : Name_Text) return Boolean is
   begin
      return Image (Left) = Image (Right);
   end Same;

end DNS.Messages;
