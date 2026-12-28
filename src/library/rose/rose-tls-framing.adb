package body Rose.TLS.Framing is

   use System.Storage_Elements;

   function Body_Length
     (Data  : Storage_Array;
      First : Storage_Offset)
      return Storage_Count
   is (Storage_Count (Data (First)) * 65536
       + Storage_Count (Data (First + 1)) * 256
       + Storage_Count (Data (First + 2)));
   --  The three-byte length of a handshake message at Data (First).

   function Fragment_Length (Item : Record_Reader) return Storage_Count
   is (Storage_Count (Item.Buffer (4)) * 256
       + Storage_Count (Item.Buffer (5)));
   --  The length in the header, once it has arrived.

   ---------
   -- Add --
   ---------

   procedure Add
     (Item     : in out Message_Reader;
      Fragment : System.Storage_Elements.Storage_Array;
      Result   : out Outcome)
   is
   begin
      if Fragment'Length = 0 then
         Result := Failure (Unexpected_Message);
         return;
      elsif Fragment'Length > Item.Capacity - Item.Filled then
         Result := Failure (Internal_Error);
         return;
      end if;

      Item.Buffer (Item.Filled + 1 .. Item.Filled + Fragment'Length) :=
        Fragment;
      Item.Filled := Item.Filled + Fragment'Length;

      if Item.Filled >= Handshake_Header_Length
        and then Body_Length (Item.Buffer, 2)
                   > Item.Capacity - Handshake_Header_Length
      then
         Result := Failure (Internal_Error);
      else
         Result := Success;
      end if;
   end Add;

   ---------
   -- Add --
   ---------

   procedure Add
     (Item     : in out Message_Reader;
      Fragment : System.Storage_Elements.Storage_Array;
      Taken    : out System.Storage_Elements.Storage_Count;
      Result   : out Outcome)
   is
   begin
      Taken := 0;
      if Fragment'Length = 0 then
         Result := Failure (Unexpected_Message);
         return;
      end if;

      Taken := Storage_Count'Min (Fragment'Length, Room (Item));
      Item.Buffer (Item.Filled + 1 .. Item.Filled + Taken) :=
        Fragment (Fragment'First .. Fragment'First + Taken - 1);
      Item.Filled := Item.Filled + Taken;

      if Item.Filled >= Handshake_Header_Length
        and then Body_Length (Item.Buffer, 2)
                   > Item.Capacity - Handshake_Header_Length
      then
         Result := Failure (Internal_Error);
      else
         Result := Success;
      end if;
   end Add;

   ----------
   -- Feed --
   ----------

   procedure Feed
     (Item   : in out Record_Reader;
      Data   : System.Storage_Elements.Storage_Array;
      Used   : out System.Storage_Elements.Storage_Count;
      Result : out Outcome)
   is
      Wanted : Storage_Count;
      Count  : Storage_Count;
   begin
      Used := 0;
      Result := Success;
      while not Item.Whole and then Used < Data'Length loop
         if Item.Filled < Record_Header_Length then
            Wanted := Record_Header_Length - Item.Filled;
         else
            Wanted :=
              Record_Header_Length + Fragment_Length (Item) - Item.Filled;
         end if;
         Count := Storage_Count'Min (Wanted, Data'Length - Used);
         Item.Buffer (Item.Filled + 1 .. Item.Filled + Count) :=
           Data (Data'First + Used .. Data'First + Used + Count - 1);
         Item.Filled := Item.Filled + Count;
         Used := Used + Count;

         if Item.Filled = Record_Header_Length and then Count = Wanted then
            case Content_Type (Item.Buffer (1)) is
               when Change_Cipher_Spec_Content
                  | Alert_Content
                  | Handshake_Content
                  | Application_Data_Content =>
                  null;
               when others =>
                  Result := Failure (Unexpected_Message);
                  return;
            end case;
            if Fragment_Length (Item) > Max_Ciphertext_Length then
               Result := Failure (Record_Overflow);
               return;
            end if;
         end if;

         if Item.Filled >= Record_Header_Length
           and then Item.Filled = Record_Header_Length + Fragment_Length (Item)
         then
            Item.Whole := True;
         end if;
      end loop;
   end Feed;

   ----------------
   -- Has_Message --
   ----------------

   function Has_Message (Item : Message_Reader) return Boolean is
   begin
      return Item.Filled >= Handshake_Header_Length
        and then Item.Filled - Handshake_Header_Length
                   >= Body_Length (Item.Buffer, 2);
   end Has_Message;

   ----------------
   -- Has_Record --
   ----------------

   function Has_Record (Item : Record_Reader) return Boolean is
   begin
      return Item.Whole;
   end Has_Record;

   ------------
   -- Header --
   ------------

   function Header (Item : Record_Reader) return Record_Header is
   begin
      return (Kind   => Content_Type (Item.Buffer (1)),
              Length => Fragment_Length (Item));
   end Header;

   --------------
   -- Is_Empty --
   --------------

   function Is_Empty (Item : Message_Reader) return Boolean is
   begin
      return Item.Filled = 0;
   end Is_Empty;

   ------------------
   -- Message_Kind --
   ------------------

   function Message_Kind (Item : Message_Reader) return Handshake_Type is
   begin
      return Handshake_Type (Item.Buffer (1));
   end Message_Kind;

   --------------------
   -- Message_Length --
   --------------------

   function Message_Length
     (Item : Message_Reader)
      return System.Storage_Elements.Storage_Count
   is
   begin
      return Handshake_Header_Length + Body_Length (Item.Buffer, 2);
   end Message_Length;

   ----------------
   -- Put_Header --
   ----------------

   procedure Put_Header
     (Header  : Record_Header;
      Into    : out Header_Bytes;
      Initial : Boolean := False)
   is
   begin
      Into :=
        (Storage_Element (Header.Kind),
         3,
         (if Initial then 1 else 3),
         Storage_Element (Header.Length / 256),
         Storage_Element (Header.Length mod 256));
   end Put_Header;

   --------------------
   -- Put_Key_Update --
   --------------------

   procedure Put_Key_Update
     (Request_Update : Boolean;
      Into           : out System.Storage_Elements.Storage_Array)
   is
   begin
      Into :=
        (Storage_Element (Key_Update), 0, 0, 1,
         (if Request_Update then 1 else 0));
   end Put_Key_Update;

   ----------------
   -- Raw_Header --
   ----------------

   function Raw_Header (Item : Record_Reader) return Header_Bytes is
   begin
      return Item.Buffer (1 .. Record_Header_Length);
   end Raw_Header;

   ---------------------
   -- Read_Key_Update --
   ---------------------

   procedure Read_Key_Update
     (Message        : System.Storage_Elements.Storage_Array;
      Request_Update : out Boolean;
      Result         : out Outcome)
   is
   begin
      Request_Update := False;
      if Message'Length /= Key_Update_Length
        or else Body_Length (Message, Message'First + 1) /= 1
      then
         Result := Failure (Decode_Error);
         return;
      end if;

      case Message (Message'Last) is
         when 0 =>
            Result := Success;
         when 1 =>
            Request_Update := True;
            Result := Success;
         when others =>
            Result := Failure (Illegal_Parameter);
      end case;
   end Read_Key_Update;

   -----------
   -- Reset --
   -----------

   procedure Reset (Item : out Record_Reader) is
   begin
      Item.Filled := 0;
      Item.Whole := False;
   end Reset;

   -----------
   -- Reset --
   -----------

   procedure Reset (Item : in out Message_Reader) is
   begin
      Item.Filled := 0;
   end Reset;

   ----------
   -- Room --
   ----------

   function Room
     (Item : Message_Reader)
      return System.Storage_Elements.Storage_Count
   is
   begin
      return Item.Capacity - Item.Filled;
   end Room;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item     : in out Record_Reader;
      Fragment : out System.Storage_Elements.Storage_Array)
   is
   begin
      Fragment :=
        Item.Buffer
          (Record_Header_Length + 1 .. Record_Header_Length + Fragment'Length);
      Item.Filled := 0;
      Item.Whole := False;
   end Take;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item    : in out Message_Reader;
      Message : out System.Storage_Elements.Storage_Array)
   is
      Length : constant Storage_Count := Message'Length;
      Left   : constant Storage_Count := Item.Filled - Length;
   begin
      Message := Item.Buffer (1 .. Length);
      Item.Buffer (1 .. Left) := Item.Buffer (Length + 1 .. Item.Filled);
      Item.Filled := Left;
   end Take;

end Rose.TLS.Framing;
