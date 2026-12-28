with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;

with System.Storage_Elements;

with Rose.Clock;
with Rose.DER;
with Rose.Invocation;
with Rose.Random;
with Rose.Server;
with Rose.System_Calls;
with Rose.TLS.Client;
with Rose.Words;

with Rose.Interfaces.Network.Connection.Client;
with Rose.Interfaces.Network.Service.Client;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Server;

with Http.Messages;
with Http.Secure;

package body Http_Reader_Server is

   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use type Http.Messages.Failure_Kind;

   package Reader_Server renames
     Rose.Interfaces.Streams.Releasable_Reader.Server;

   Exit_Bit : constant := 8;
   --  Release raises it, so that the process ends at its next receive,
   --  once the reply to Release has gone.

   Context : aliased Rose.Server.Server_Context;

   Remote     : Rose.Interfaces.Network.Service.Client.Service_Client;
   Connection : Rose.Interfaces.Network.Connection.Client.Connection_Client;
   Connected  : Boolean := False;

   Host_Field : Unbounded_String;
   Target     : Unbounded_String;

   Anchors_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The PEM certificates of https's trust anchors, or null for http.

   function Is_Secure return Boolean
   is (Rose.Capabilities."/=" (Anchors_Cap,
                                Rose.Capabilities.Null_Capability));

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

   type Phase_Kind is (Waiting, Reading_Body, Ended, Failed);
   --  Waiting: the first read hasn't come. Reading_Body: the head was
   --  good, and reads return the body. Ended: the body has all been read.
   --  Failed: the transfer failed, and every read fails.

   Phase : Phase_Kind := Waiting;

   Head_Buffer : Stream_Element_Array (1 .. Http.Messages.Max_Head_Size) :=
                   (others => 0);
   Held_First  : Stream_Element_Offset := 1;
   Held_Last   : Stream_Element_Offset := 0;
   --  The part of the body that came with the head is Head_Buffer
   --  (Held_First .. Held_Last), and reads return it first.

   Has_Length : Boolean := False;
   Remaining  : Stream_Element_Count := 0;
   --  If Has_Length, how much of the body is still to be read.

   Exit_Signal : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;

   procedure Disconnect;
   --  Release the connection, if there is one. A failure is ignored: the
   --  connection is no use either way.

   procedure Exit_Process (Status : Integer);
   pragma Import (C, Exit_Process, "exit");
   pragma No_Return (Exit_Process);
   --  End the process, which destroys its bank (ADR 0015).

   procedure Fail (Message : String)
     with No_Return;
   --  The transfer has failed: close the connection, and raise with
   --  Message. Every later read fails too.

   procedure On_Exit_Signal;
   --  The reader was released: end.

   procedure Receive
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  Some of the response, or none at its end: through TLS for https.
   --  Fails the transfer if TLS fails, and raises if the connection does.

   procedure Send (Data : Stream_Element_Array);
   --  Send Data: through TLS for https.

   procedure Start_TLS;
   --  Make the TLS handshake on the connection, with the trust anchors,
   --  random values for secrets (ADR 0016) and the clock (ADR 0071,
   --  sections 3 to 5). Fails the transfer if any is missing, or if the
   --  handshake fails.

   procedure Start;
   --  Connect, send the request, and read the head of the response, past
   --  any interim (1xx) responses. Fails unless the status is 2xx.

   type Reader_Object is
     limited new Reader_Server.Releasable_Reader_Interface with null record;

   overriding function Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  Start the transfer at the first read. Then give some of the body,
   --  or nothing once it has all been read.

   overriding procedure Release (Item : in out Reader_Object);
   --  Close the connection, and end once the reply has gone. The
   --  generated handler then detaches the reader.

   The_Reader : aliased Reader_Object;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Service       : Rose.Capabilities.Capability;
      Host          : String;
      Path          : String;
      Anchors       : Rose.Capabilities.Capability;
      Output        : out Rose.Capabilities.Capability)
   is
   begin
      if not Http.Messages.Valid_Host (Host) then
         raise Constraint_Error with "http_reader: not a host: " & Host;
      elsif not Http.Messages.Valid_Target (Path) then
         raise Constraint_Error with "http_reader: not a path: " & Path;
      end if;

      Host_Field := To_Unbounded_String (Host);
      Target := To_Unbounded_String (Path);
      Anchors_Cap := Anchors;
      Rose.Interfaces.Network.Service.Client.Open (Remote, Service);

      Rose.Server.Set_Signal_Handler
        (Context, Exit_Bit, On_Exit_Signal'Access);
      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Exit_Signal := Rose.System_Calls.Create_Signal_Cap (Exit_Bit);

      Reader_Server.Attach (Context, The_Reader'Access);
      Output := The_Reader.Releasable_Reader_Cap;
   end Create_Server;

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

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Phase := Failed;
      Disconnect;
      raise Constraint_Error with "http_reader: " & Message;
   end Fail;

   --------------------
   -- On_Exit_Signal --
   --------------------

   procedure On_Exit_Signal is
   begin
      Exit_Process (0);
   end On_Exit_Signal;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
      Want : Stream_Element_Count;
   begin
      Buffer := (others => 0);
      Last := Buffer'First - 1;

      case Phase is
         when Failed =>
            raise Constraint_Error with "http_reader: the transfer failed";
         when Ended =>
            return;
         when Waiting =>
            begin
               Start;
            exception
               when E : Http.Secure.TLS_Error =>
                  Fail (Ada.Exceptions.Exception_Message (E));
               when others =>
                  if Phase = Failed then
                     raise;
                  end if;
                  Fail ("the connection failed");
            end;
         when Reading_Body =>
            null;
      end case;

      if Buffer'Length = 0 then
         return;
      end if;

      --  What came with the head comes first.

      if Held_First <= Held_Last then
         Want :=
           Stream_Element_Count'Min
             (Buffer'Length, Held_Last - Held_First + 1);
         Buffer (Buffer'First .. Buffer'First + Want - 1) :=
           Head_Buffer (Held_First .. Held_First + Want - 1);
         Held_First := Held_First + Want;
         Last := Buffer'First + Want - 1;
         if Has_Length then
            Remaining := Remaining - Want;
         end if;
         return;
      end if;

      if Has_Length and then Remaining = 0 then
         Phase := Ended;
         Disconnect;
         return;
      end if;

      Want :=
        (if Has_Length
         then Stream_Element_Count'Min (Buffer'Length, Remaining)
         else Buffer'Length);

      begin
         Receive (Buffer (Buffer'First .. Buffer'First + Want - 1), Last);
      exception
         when E : Http.Secure.TLS_Error =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when others =>
            Fail ("the connection failed");
      end;

      if Last < Buffer'First then

         --  The far end has closed the connection. That is the end of a
         --  body without a length, and too soon for one with a length.

         if Has_Length then
            Fail ("the body ended early");
         end if;

         Phase := Ended;
         Disconnect;
      elsif Has_Length then
         Remaining := Remaining - (Last - Buffer'First + 1);
      end if;
   end Read;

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
   end Receive;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Reader_Object) is
      pragma Unreferenced (Item);
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Disconnect;
      Rose.System_Calls.Initialize_Send (Params, Exit_Signal);
      Rose.System_Calls.Invoke_Capability (Params);
   end Release;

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
   end Send;

   -----------
   -- Start --
   -----------

   procedure Start is
      use Http.Messages;
      Text  : constant String :=
                Request (To_String (Host_Field), To_String (Target));
      Data  : Stream_Element_Array (1 .. Text'Length);
      Count : Stream_Element_Offset := 0;
      Ends  : Stream_Element_Offset;
      Got   : Stream_Element_Offset;
      Item  : Http.Messages.Head;
   begin
      for I in Data'Range loop
         Data (I) :=
           Character'Pos (Text (Text'First + Natural (I - Data'First)));
      end loop;

      declare
         Opened : Rose.Interfaces.Network.Connection.Connection_Object'Class
           := Remote.Connect;
      begin
         Rose.Interfaces.Network.Connection.Client.Open
           (Connection, Opened.Connection_Cap);
         Connected := True;
      end;

      if Is_Secure then
         Start_TLS;
      end if;

      Send (Data);

      loop
         Ends := Head_End (Head_Buffer (1 .. Count));
         if Ends < 1 then
            if Count = Head_Buffer'Last then
               Fail ("the response's head is too long");
            end if;

            Receive (Head_Buffer (Count + 1 .. Head_Buffer'Last), Got);
            if Got <= Count then
               Fail ("the connection closed before the head ended");
            end if;
            Count := Got;
         else
            Item := Parse_Head (Head_Buffer (1 .. Ends));
            if Item.Failure /= None then
               Fail (Image (Item.Failure));
            end if;

            exit when Item.Status >= 200;

            --  An interim response, such as 100 Continue: the final one
            --  follows it.

            Head_Buffer (1 .. Count - Ends) := Head_Buffer (Ends + 1 .. Count);
            Count := Count - Ends;
         end if;
      end loop;

      if Item.Status not in 200 .. 299 then
         Fail ("the server answered" & Natural'Image (Item.Status));
      end if;

      Held_First := Ends + 1;
      Held_Last := Count;

      if not Has_Body (Item) then
         Has_Length := True;
         Remaining := 0;
      elsif Item.Has_Length then
         Has_Length := True;
         Remaining := Item.Length;
      end if;

      --  Anything after the body is no part of it.

      if Has_Length then
         Held_Last :=
           Stream_Element_Offset'Min (Held_Last, Held_First + Remaining - 1);
      end if;

      Phase := Reading_Body;
   end Start;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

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
         Fail ("https needs random numbers, and there is no service");
      end if;
      Rose.Random.Fill_Secret (Secret, Seeded);
      if not Seeded then
         Fail ("random numbers for https aren't ready yet");
      end if;
      Random := (Client_Random => Secret (1 .. 32),
                 Private_Key   => Secret (33 .. 64));
      Secret := (others => 0);

      if not Rose.Clock.Is_Open then
         Fail ("https needs the clock, and there is none");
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
               Fail ("the trust anchors are too long");
            end if;
            for I in 1 .. Last loop
               Text (Length + Storage_Offset (I)) :=
                 Storage_Element (Buffer (I));
            end loop;
            Length := Length + Storage_Count (Last);
         end loop;
         Reader.Release;
      exception
         when others =>
            if Phase = Failed then
               raise;
            end if;
            Fail ("the trust anchors can't be read");
      end;

      Session.Start
        (Over    => The_Channel'Access,
         Host    => Http.Secure.Server_Name (To_String (Host_Field)),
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

end Http_Reader_Server;
