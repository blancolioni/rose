with Rose.TLS.Hello;
with Rose.X509.Paths;

package body Http.Secure is

   use System.Storage_Elements;
   use Rose.TLS;
   use Rose.TLS.Client;

   procedure Put
     (Item : in out Session;
      Data : Storage_Array);
   --  Write Data to the channel.

   procedure Step (Item : in out Session);
   --  Give the client what came from the channel, reading more if it has
   --  all been given: the client takes up to one record. Send what it
   --  answers, and hold the data that came. Raises TLS_Error if the
   --  connection fails.

   function Reason (Item : Connection) return String
     with Pre => Current_Phase (Item) = Failed;
   --  Why Item failed, for the user.

   function Image (Alert : Alert_Description) return String;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Session) is
      Last : Storage_Offset;
   begin
      if Item.Connection /= null
        and then Current_Phase (Item.Connection.all) /= Failed
        and then Can_Send (Item.Connection.all)
      then
         Close (Item.Connection.all, Item.Output, Last);
         begin
            Put (Item, Item.Output (1 .. Last));
         exception
            when others =>
               null;
         end;
      end if;
   end Close;

   -----------
   -- Image --
   -----------

   function Image (Alert : Alert_Description) return String is
      Number : constant String := Alert_Description'Image (Alert);
   begin
      return Number (Number'First + 1 .. Number'Last);
   end Image;

   -------------
   -- Is_Name --
   -------------

   function Is_Name (Host : String) return Boolean is
   begin

      --  A name whose last label is all digits is refused: so is an IPv4
      --  address, and an IPv6 one has colons.

      return Rose.TLS.Hello.Is_Valid_Host (Host);
   end Is_Name;

   ----------
   -- Put --
   ----------

   procedure Put
     (Item : in out Session;
      Data : Storage_Array)
   is
      Bytes : Ada.Streams.Stream_Element_Array
                (1 .. Ada.Streams.Stream_Element_Offset (Data'Length));
   begin
      if Data'Length = 0 then
         return;
      end if;
      for I in Bytes'Range loop
         Bytes (I) :=
           Ada.Streams.Stream_Element
             (Data (Data'First + Storage_Offset (I) - 1));
      end loop;
      Item.Over.Write (Bytes);
   end Put;

   ----------
   -- Read --
   ----------

   procedure Read
     (Item   : in out Session;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Count : Storage_Count;
   begin
      Buffer := (others => 0);
      Last := Buffer'First - 1;
      if Buffer'Length = 0 then
         return;
      end if;

      while Item.Held_First > Item.Held_Last loop
         case Current_Phase (Item.Connection.all) is
            when Closed =>
               return;
            when Failed =>
               raise TLS_Error with Reason (Item.Connection.all);
            when others =>
               if not Can_Receive (Item.Connection.all) then
                  return;
               end if;
         end case;

         Step (Item);
      end loop;

      Count :=
        Storage_Count'Min
          (Storage_Count (Buffer'Length),
           Item.Held_Last - Item.Held_First + 1);
      for I in 0 .. Count - 1 loop
         Buffer (Buffer'First + Ada.Streams.Stream_Element_Offset (I)) :=
           Ada.Streams.Stream_Element (Item.Plain (Item.Held_First + I));
      end loop;
      Item.Held_First := Item.Held_First + Count;
      Last := Buffer'First + Ada.Streams.Stream_Element_Offset (Count) - 1;
   end Read;

   ------------
   -- Reason --
   ------------

   function Reason (Item : Connection) return String is
      use all type Rose.X509.Paths.Failure;
      Alert : constant String := Image (Error (Item));
   begin
      if not Error_Was_Sent (Item) then
         return "the server ended TLS with alert " & Alert;
      end if;

      case Certificate_Result (Item).Reason is
         when None =>
            return "the server's TLS was wrong (alert " & Alert & " sent)";
         when Untrusted_Clock =>
            return "the clock isn't trusted, so certificates can't be"
              & " checked";
         when Expired =>
            return "the certificate has expired";
         when Not_Yet_Valid =>
            return "the certificate isn't valid yet";
         when Unknown_Issuer =>
            return "the certificate's issuer isn't trusted";
         when Name_Mismatch =>
            return "the certificate is for another host";
         when Not_For_Servers =>
            return "the certificate isn't for a server";
         when Bad_Signature =>
            return "a certificate's signature is wrong";
         when Malformed =>
            return "a certificate can't be read";
         when Unsupported_Algorithm =>
            return "a certificate's algorithm isn't supported";
         when Not_A_CA =>
            return "a certificate that isn't a CA's signed another";
         when Path_Too_Long =>
            return "the certificate chain is too long";
         when Unknown_Critical | Unsupported_Constraint =>
            return "a certificate has a constraint that isn't supported";
      end case;
   end Reason;

   -----------------
   -- Server_Name --
   -----------------

   function Server_Name (Host_Field : String) return String is
   begin
      for I in reverse Host_Field'Range loop
         if Host_Field (I) = ':' then
            return Host_Field (Host_Field'First .. I - 1);
         elsif Host_Field (I) not in '0' .. '9' then
            exit;
         end if;
      end loop;
      return Host_Field;
   end Server_Name;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item    : in out Session;
      Over    : not null access Channel'Class;
      Host    : String;
      Anchors : System.Storage_Elements.Storage_Array;
      Random  : Rose.TLS.Client.Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean)
   is
      Last : Storage_Offset;
   begin
      if not Is_Name (Host) then
         raise TLS_Error with "https needs a host name, not " & Host;
      end if;

      Item.Over := Over.all'Unchecked_Access;
      --  The anchors go straight to the heap, numbered from 1: a bundle
      --  can be bigger than the stack, which the handshake under this
      --  needs (#2339).

      Item.Anchors := new Storage_Array (1 .. Anchors'Length);
      Item.Anchors.all := Anchors;
      Item.Connection :=
        new Connection (Anchors => Item.Anchors, Capacity => Capacity);

      Start (Item.Connection.all, Host, Random, Now, Trusted,
             Item.Output, Last);
      Put (Item, Item.Output (1 .. Last));

      --  Step raises if the handshake fails, so it ends established.

      while Current_Phase (Item.Connection.all) = Handshaking loop
         Step (Item);
      end loop;
   end Start;

   ----------
   -- Step --
   ----------

   procedure Step (Item : in out Session) is
      Used       : Storage_Count;
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
   begin
      if Item.Raw_First > Item.Raw_Last then
         Item.Over.Read (Item.Raw, Item.Raw_Last);
         Item.Raw_First := Item.Raw'First;
         if Item.Raw_Last < Item.Raw_First then
            raise TLS_Error with
              (if Current_Phase (Item.Connection.all) = Handshaking
               then "the connection closed during the TLS handshake"
               else "the connection ended without TLS's close_notify");
         end if;
      end if;

      declare
         Data : Storage_Array
                  (1 .. Storage_Offset (Item.Raw_Last - Item.Raw_First + 1));
      begin
         for I in Data'Range loop
            Data (I) :=
              Storage_Element
                (Item.Raw (Item.Raw_First
                           + Ada.Streams.Stream_Element_Offset (I) - 1));
         end loop;

         Receive (Item.Connection.all, Data, Used, Item.Output, Last,
                  Item.Plain, Plain_Last);
         Item.Raw_First :=
           Item.Raw_First + Ada.Streams.Stream_Element_Offset (Used);
      end;

      Item.Held_First := Item.Plain'First;
      Item.Held_Last := Plain_Last;

      if Current_Phase (Item.Connection.all) = Failed then
         begin
            Put (Item, Item.Output (1 .. Last));
         exception
            when others =>
               null;
         end;
         raise TLS_Error with Reason (Item.Connection.all);
      end if;

      Put (Item, Item.Output (1 .. Last));
   end Step;

   -----------
   -- Write --
   -----------

   procedure Write
     (Item : in out Session;
      Data : Ada.Streams.Stream_Element_Array)
   is
      Next : Ada.Streams.Stream_Element_Offset := Data'First;
   begin
      while Next <= Data'Last loop
         if Current_Phase (Item.Connection.all) = Failed then
            raise TLS_Error with Reason (Item.Connection.all);
         elsif not Can_Send (Item.Connection.all) then
            raise TLS_Error with "the TLS connection is closed";
         end if;

         declare
            Count : constant Ada.Streams.Stream_Element_Offset :=
                      Ada.Streams.Stream_Element_Offset'Min
                        (Data'Last - Next + 1, Max_Plaintext_Length);
            Piece : Storage_Array (1 .. Storage_Offset (Count));
            Last  : Storage_Offset;
         begin
            for I in Piece'Range loop
               Piece (I) :=
                 Storage_Element
                   (Data (Next + Ada.Streams.Stream_Element_Offset (I) - 1));
            end loop;
            Send (Item.Connection.all, Piece, Item.Output, Last);
            Put (Item, Item.Output (1 .. Last));
            Next := Next + Count;
         end;
      end loop;
   end Write;

end Http.Secure;
