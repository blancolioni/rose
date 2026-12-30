with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;

with System.Storage_Elements;

with Rose.Clock;
with Rose.DER;
with Rose.Random;
with Rose.TLS.Client;
with Rose.Words;

with Rose.Interfaces.Network.Connection.Client;
with Rose.Interfaces.Network.Service.Client;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader;

with Http.Secure;

package body Http_Transfer is

   use Ada.Strings.Unbounded;
   use type Http.Messages.Failure_Kind;

   Remote     : Rose.Interfaces.Network.Service.Client.Service_Client;
   Connection : Rose.Interfaces.Network.Connection.Client.Connection_Client;
   Connected  : Boolean := False;

   Host_Text : Unbounded_String;

   Anchors_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The PEM certificates of https's trust anchors, or null for http.

   type Connection_Channel is new Http.Secure.Channel with null record;
   --  The connection, for TLS.

   overriding procedure Read
     (Item   : in out Connection_Channel;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Write
     (Item : in out Connection_Channel;
      Data : Stream_Element_Array);

   The_Channel : aliased Connection_Channel;
   Session     : Http.Secure.Session;
   --  The TLS session over the connection, for https (ADR 0071, section
   --  2). Its keys are in this process alone, and end with it.

   procedure Start_TLS;
   --  Make the TLS handshake on the connection.

   -------------
   -- Connect --
   -------------

   procedure Connect is
   begin
      declare
         Opened : Rose.Interfaces.Network.Connection.Connection_Object'Class
           := Remote.Connect;
      begin
         Rose.Interfaces.Network.Connection.Client.Open
           (Connection, Opened.Connection_Cap);
         Connected := True;
      end;

      if Is_Secure then
         begin
            Start_TLS;
         exception
            when E : Http.Secure.TLS_Error =>
               raise Transfer_Error with Ada.Exceptions.Exception_Message (E);
         end;
      end if;
   end Connect;

   ----------------
   -- Disconnect --
   ----------------

   procedure Disconnect is
   begin
      if Connected then
         Connected := False;
         if Is_Secure and then Http.Secure.Is_Started (Session) then
            Session.Close;
         end if;
         begin
            Connection.Close;
         exception
            when others =>
               null;
         end;
      end if;
   end Disconnect;

   ----------------
   -- Host_Field --
   ----------------

   function Host_Field return String is
   begin
      return To_String (Host_Text);
   end Host_Field;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Service : Rose.Capabilities.Capability;
      Host    : String;
      Anchors : Rose.Capabilities.Capability)
   is
   begin
      Host_Text := To_Unbounded_String (Host);
      Anchors_Cap := Anchors;
      Rose.Interfaces.Network.Service.Client.Open (Remote, Service);
   end Initialize;

   ------------------
   -- Is_Connected --
   ------------------

   function Is_Connected return Boolean is
   begin
      return Connected;
   end Is_Connected;

   ---------------
   -- Is_Secure --
   ---------------

   function Is_Secure return Boolean is
   begin
      return Rose.Capabilities."/="
        (Anchors_Cap, Rose.Capabilities.Null_Capability);
   end Is_Secure;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Connection_Channel;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
   begin
      Connection.Read (Buffer, Last);
   end Read;

   ---------------
   -- Read_Head --
   ---------------

   procedure Read_Head
     (Item  : out Http.Messages.Head;
      Ends  : out Stream_Element_Offset;
      Count : out Stream_Element_Offset)
   is
      use Http.Messages;
      Got : Stream_Element_Offset;
   begin
      Count := 0;
      loop
         Ends := Head_End (Head_Buffer (1 .. Count));
         if Ends < 1 then
            if Count = Head_Buffer'Last then
               raise Transfer_Error with "the response's head is too long";
            end if;

            Receive (Head_Buffer (Count + 1 .. Head_Buffer'Last), Got);
            if Got <= Count then
               raise Transfer_Error
                 with "the connection closed before the head ended";
            end if;
            Count := Got;
         else
            Item := Parse_Head (Head_Buffer (1 .. Ends));
            if Item.Failure /= None then
               raise Transfer_Error with Image (Item.Failure);
            end if;

            exit when Item.Status >= 200;

            --  An interim response, such as 100 Continue: the final one
            --  follows it.

            Head_Buffer (1 .. Count - Ends) := Head_Buffer (Ends + 1 .. Count);
            Count := Count - Ends;
         end if;
      end loop;
   end Read_Head;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
   begin
      if Is_Secure then
         Session.Read (Buffer, Last);
      else
         Connection.Read (Buffer, Last);
      end if;
   exception
      when E : Http.Secure.TLS_Error =>
         raise Transfer_Error with Ada.Exceptions.Exception_Message (E);
   end Receive;

   ----------
   -- Send --
   ----------

   procedure Send (Data : Stream_Element_Array) is
   begin
      if Is_Secure then
         Session.Write (Data);
      else
         Connection.Write (Data);
      end if;
   exception
      when E : Http.Secure.TLS_Error =>
         raise Transfer_Error with Ada.Exceptions.Exception_Message (E);
   end Send;

   ----------
   -- Send --
   ----------

   procedure Send (Text : String) is
      Data : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Data'Range loop
         Data (I) :=
           Character'Pos (Text (Text'First + Natural (I - Data'First)));
      end loop;
      Send (Data);
   end Send;

   ---------------
   -- Start_TLS --
   ---------------

   procedure Start_TLS is
      use System.Storage_Elements;
      use type Rose.Words.Word_64;
      type Text_Access is access Storage_Array;
      procedure Free is
        new Ada.Unchecked_Deallocation (Storage_Array, Text_Access);
      Anchors  : Rose.Interfaces.Streams.Readable.Client.Readable_Client;
      Text     : Text_Access :=
                   new Storage_Array (1 .. Http.Secure.Max_Anchors_Length);
      Length   : Storage_Count := 0;
      Random   : Rose.TLS.Client.Randomness;
      Secret   : Storage_Array (1 .. 64);
      Seeded   : Boolean;
   begin
      if not Rose.Random.Has_Service then
         raise Transfer_Error
           with "https needs random numbers, and there is no service";
      end if;
      Rose.Random.Fill_Secret (Secret, Seeded);
      if not Seeded then
         raise Transfer_Error
           with "random numbers for https aren't ready yet";
      end if;
      Random := (Client_Random => Secret (1 .. 32),
                 Private_Key   => Secret (33 .. 64));
      Secret := (others => 0);

      if not Rose.Clock.Is_Open then
         raise Transfer_Error with "https needs the clock, and there is none";
      end if;

      --  The trust anchors, read to their end.

      Rose.Interfaces.Streams.Readable.Client.Open (Anchors, Anchors_Cap);
      declare
         Reader : Rose.Interfaces.Streams.Releasable_Reader
                    .Releasable_Reader_Object'Class :=
                      Anchors.Open_Reader;
         Buffer : Stream_Element_Array (1 .. 4_096);
         Last   : Stream_Element_Offset;
      begin
         loop
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            if Length + Storage_Count (Last) > Text'Length then
               Reader.Release;
               raise Transfer_Error with "the trust anchors are too long";
            end if;
            for I in 1 .. Last loop
               Text (Length + Storage_Offset (I)) :=
                 Storage_Element (Buffer (I));
            end loop;
            Length := Length + Storage_Count (Last);
         end loop;
         Reader.Release;
      exception
         when Transfer_Error =>
            raise;
         when others =>
            raise Transfer_Error with "the trust anchors can't be read";
      end;

      Session.Start
        (Over    => The_Channel'Access,
         Host    => Http.Secure.Server_Name (To_String (Host_Text)),
         Anchors => Text (1 .. Length),
         Random  => Random,
         Now     => Rose.DER.Seconds (Rose.Clock.Realtime / 1_000_000_000),
         Trusted => Rose.Clock.Realtime_Is_Trusted);
      Random.Private_Key := (others => 0);
      Free (Text);
   exception
      when others =>

         --  A start that fails, before the handshake or in it, mustn't
         --  leave the key share's private key behind (#2344).

         Random.Private_Key := (others => 0);
         Secret := (others => 0);
         Free (Text);
         raise;
   end Start_TLS;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item : in out Connection_Channel;
      Data : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      Connection.Write (Data);
   end Write;

end Http_Transfer;
