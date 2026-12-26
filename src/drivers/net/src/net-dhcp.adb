package body Net.DHCP is

   use Interfaces;
   use type Octet;

   Boot_Request : constant := 1;
   Boot_Reply   : constant := 2;
   Ethernet_Type : constant := 1;

   Cookie : constant Unsigned_32 := 16#6382_5363#;

   Option_Pad         : constant := 0;
   Option_Mask        : constant := 1;
   Option_Router      : constant := 3;
   Option_DNS         : constant := 6;
   Option_NTP         : constant := 42;
   Option_Requested   : constant := 50;
   Option_Lease_Time  : constant := 51;
   Option_Type        : constant := 53;
   Option_Server_Id   : constant := 54;
   Option_Parameters  : constant := 55;
   Option_Renewal     : constant := 58;
   Option_Rebinding   : constant := 59;
   Option_End         : constant := 255;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Data  : Octets;
      Item  : out Message;
      Valid : out Boolean)
   is
      F : constant Index := Data'First;
      I : Index;
   begin
      Item := (others => <>);
      Valid := False;

      if Data'Length < Header_Size
        or else Data (F) /= Boot_Reply
        or else Data (F + 1) /= Ethernet_Type
        or else Data (F + 2) /= 6
        or else Get_32 (Data, F + 236) /= Cookie
      then
         return;
      end if;

      Item.Xid := Get_32 (Data, F + 4);
      Item.Your_Address := Get_IPv4 (Data, F + 16);
      Item.Client_MAC := Get_MAC (Data, F + 28);

      I := F + Header_Size;
      loop
         if I > Data'Last then

            --  Options may end without an end option, when the data
            --  ends.

            exit;
         end if;

         declare
            Code : constant Octet := Data (I);
         begin
            if Code = Option_End then
               exit;
            elsif Code = Option_Pad then
               I := I + 1;
            else
               if I + 1 > Data'Last then
                  return;
               end if;

               declare
                  Length : constant Index := Index (Data (I + 1));
                  First  : constant Index := I + 2;
                  Last   : constant Index := First + Length - 1;
               begin
                  if Last > Data'Last then
                     return;
                  end if;

                  case Code is
                     when Option_Type =>
                        if Length /= 1
                          or else Data (First) not in 1 .. 8
                        then
                           return;
                        end if;
                        Item.Kind := Message_Kind'Val (Data (First));
                     when Option_Server_Id =>
                        if Length /= 4 then
                           return;
                        end if;
                        Item.Server_Id := Get_IPv4 (Data, First);
                     when Option_Lease_Time =>
                        if Length /= 4 then
                           return;
                        end if;
                        Item.Lease_Time := Get_32 (Data, First);
                     when Option_Renewal =>
                        if Length /= 4 then
                           return;
                        end if;
                        Item.Renewal_Time := Get_32 (Data, First);
                     when Option_Rebinding =>
                        if Length /= 4 then
                           return;
                        end if;
                        Item.Rebinding_Time := Get_32 (Data, First);
                     when Option_Mask =>
                        if Length /= 4 then
                           return;
                        end if;
                        Item.Has_Mask := True;
                        Item.Mask := Get_IPv4 (Data, First);
                     when Option_Router =>
                        if Length = 0 or else Length mod 4 /= 0 then
                           return;
                        end if;
                        Item.Router := Get_IPv4 (Data, First);
                     when Option_DNS =>
                        if Length = 0 or else Length mod 4 /= 0 then
                           return;
                        end if;
                        for N in 0 .. Length / 4 - 1 loop
                           exit when Item.Name_Server_Count
                             = Max_Name_Servers;
                           Item.Name_Server_Count :=
                             Item.Name_Server_Count + 1;
                           Item.Name_Servers (Item.Name_Server_Count) :=
                             Get_IPv4 (Data, First + 4 * N);
                        end loop;
                     when Option_NTP =>
                        if Length = 0 or else Length mod 4 /= 0 then
                           return;
                        end if;
                        for N in 0 .. Length / 4 - 1 loop
                           exit when Item.Time_Server_Count
                             = Max_Time_Servers;
                           Item.Time_Server_Count :=
                             Item.Time_Server_Count + 1;
                           Item.Time_Servers (Item.Time_Server_Count) :=
                             Get_IPv4 (Data, First + 4 * N);
                        end loop;
                     when others =>
                        null;
                  end case;

                  I := Last + 1;
               end;
            end if;
         end;
      end loop;

      Valid := Item.Kind /= None;
   end Parse;

   -----------------
   -- Put_Request --
   -----------------

   procedure Put_Request
     (Data           : in out Octets;
      Kind           : Message_Kind;
      Xid            : Interfaces.Unsigned_32;
      MAC            : MAC_Address;
      Client_Address : IPv4_Address;
      Requested      : IPv4_Address;
      Server_Id      : IPv4_Address)
   is
      F : constant Index := Data'First;
      I : Index := F + Header_Size;

      function Address (Value : IPv4_Address) return Octets;

      -------------
      -- Address --
      -------------

      function Address (Value : IPv4_Address) return Octets is
         Result : Octets (1 .. 4) := (others => 0);
      begin
         Put_IPv4 (Result, 1, Value);
         return Result;
      end Address;

      procedure Option (Code : Octet; Value : Octets);

      ------------
      -- Option --
      ------------

      procedure Option (Code : Octet; Value : Octets) is
      begin
         Data (I) := Code;
         Data (I + 1) := Octet (Value'Length);
         Data (I + 2 .. I + 1 + Value'Length) := Value;
         I := I + 2 + Value'Length;
      end Option;

   begin
      Data := (others => 0);
      Data (F) := Boot_Request;
      Data (F + 1) := Ethernet_Type;
      Data (F + 2) := 6;
      Put_32 (Data, F + 4, Xid);
      if Client_Address = Any_Address then
         Put_16 (Data, F + 10, 16#8000#);
      end if;
      Put_IPv4 (Data, F + 12, Client_Address);
      Put_MAC (Data, F + 28, MAC);
      Put_32 (Data, F + 236, Cookie);

      Option (Option_Type, (1 => Message_Kind'Pos (Kind)));
      if Requested /= Any_Address then
         Option (Option_Requested, Address (Requested));
      end if;
      if Server_Id /= Any_Address then
         Option (Option_Server_Id, Address (Server_Id));
      end if;
      Option (Option_Parameters,
              (Option_Mask, Option_Router, Option_DNS, Option_NTP,
               Option_Lease_Time, Option_Renewal, Option_Rebinding));
      Data (I) := Option_End;
   end Put_Request;

end Net.DHCP;
