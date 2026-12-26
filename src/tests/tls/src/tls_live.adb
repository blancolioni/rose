with Ada.Calendar.Formatting;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with GNAT.Sockets;

with System.Storage_Elements;

with Rose.DER;
with Rose.TLS.Client;
with Rose.X509.Paths;

with Vector_Files;

--  A TLS 1.3 connection by Rose.TLS.Client over a host socket (#1864):
--
--     tls_live HOST PORT ANCHORS [-name NAME] [-record FILE]
--        [-random HEX -private HEX]
--
--  connects to HOST, or NAME if given, trusting the PEM certificates in
--  ANCHORS, asks for / and prints what happened. With -record it writes
--  the session for client_tests to replay: each step, and the bytes that
--  went each way. -random and -private fix the client random and the
--  X25519 private key, which are otherwise from /dev/urandom. make
--  test-tls-live runs it against real servers, and record.py against
--  openssl s_server.

procedure TLS_Live is

   use System.Storage_Elements;
   use type Ada.Streams.Stream_Element_Offset;
   use Rose.TLS;
   use Rose.TLS.Client;

   package Sockets renames GNAT.Sockets;

   Usage : exception;

   function Argument (Name : String) return String;
   --  The value after the argument Name, or "" if there is none.

   function Hex (Data : Storage_Array) return String;

   function Read_File (Path : String) return Storage_Array;

   function Unix_Now return Rose.DER.Seconds;

   function Random_Bytes (Count : Storage_Count) return Storage_Array;

   --------------
   -- Argument --
   --------------

   function Argument (Name : String) return String is
      use Ada.Command_Line;
   begin
      for I in 4 .. Argument_Count - 1 loop
         if Ada.Command_Line.Argument (I) = Name then
            return Ada.Command_Line.Argument (I + 1);
         end if;
      end loop;
      return "";
   end Argument;

   ---------
   -- Hex --
   ---------

   function Hex (Data : Storage_Array) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. 2 * Data'Length);
      Next      : Positive := 1;
   begin
      for Item of Data loop
         Result (Next) := Digits_Of (Natural (Item / 16) + 1);
         Result (Next + 1) := Digits_Of (Natural (Item mod 16) + 1);
         Next := Next + 2;
      end loop;
      return Result;
   end Hex;

   ------------------
   -- Random_Bytes --
   ------------------

   function Random_Bytes (Count : Storage_Count) return Storage_Array is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      Result : Storage_Array (1 .. Count);
   begin
      Open (File, In_File, "/dev/urandom");
      Storage_Array'Read (Stream (File), Result);
      Close (File);
      return Result;
   end Random_Bytes;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return Storage_Array is
      use Ada.Streams.Stream_IO;
      Size   : constant Storage_Count :=
                 Storage_Count (Ada.Directories.Size (Path));
      File   : File_Type;
      Result : Storage_Array (1 .. Size);
   begin
      Open (File, In_File, Path);
      Storage_Array'Read (Stream (File), Result);
      Close (File);
      return Result;
   end Read_File;

   --------------
   -- Unix_Now --
   --------------

   function Unix_Now return Rose.DER.Seconds is
      use type Ada.Calendar.Time;
      Epoch : constant Ada.Calendar.Time :=
                Ada.Calendar.Formatting.Time_Of
                  (1970, 1, 1, 0.0, Time_Zone => 0);
   begin
      return Rose.DER.Seconds (Ada.Calendar.Clock - Epoch);
   end Unix_Now;

begin
   if Ada.Command_Line.Argument_Count < 3 then
      raise Usage;
   end if;

   declare
      Host_Arg  : constant String := Ada.Command_Line.Argument (1);
      Port      : constant Sockets.Port_Type :=
                    Sockets.Port_Type'Value (Ada.Command_Line.Argument (2));
      Name_Arg  : constant String := Argument ("-name");
      Name      : constant String :=
                    (if Name_Arg = "" then Host_Arg else Name_Arg);
      Record_To : constant String := Argument ("-record");
      Fixed     : constant Boolean := Argument ("-random") /= "";
      Anchors   : aliased constant Storage_Array :=
                    Read_File (Ada.Command_Line.Argument (3));
      Random    : constant Randomness :=
                    (if Fixed
                     then (Client_Random =>
                             Vector_Files.From_Hex (Argument ("-random")),
                           Private_Key   =>
                             Vector_Files.From_Hex (Argument ("-private")))
                     else (Client_Random => Random_Bytes (32),
                           Private_Key   => Random_Bytes (32)));
      Now       : constant Rose.DER.Seconds := Unix_Now;
      Item      : Connection (Anchors'Access, 65_536);
      Socket    : Sockets.Socket_Type;
      Address   : Sockets.Sock_Addr_Type;
      Log       : Ada.Text_IO.File_Type;
      Output    : Storage_Array (1 .. Max_Output_Length);
      Last      : Storage_Offset;
      Plain     : Storage_Array (1 .. Max_Plaintext_Length);
      Plain_Last : Storage_Offset;
      Got       : Natural := 0;
      Status    : String (1 .. 80) := (others => ' ');
      Status_Last : Natural := 0;

      procedure Note (Line : String);
      --  Add Line to the session, if one is recorded.

      procedure Put (Data : Storage_Array);
      --  Send Data, and note it.

      procedure Exchange;
      --  Read from the server until the connection fails or the server
      --  closes it, answering as the client says.

      --------------
      -- Exchange --
      --------------

      procedure Exchange is
         Buffer    : Ada.Streams.Stream_Element_Array (1 .. 16_384);
         Count     : Ada.Streams.Stream_Element_Offset;
         Requested : Boolean := False;
      begin
         while Current_Phase (Item) in Handshaking | Established
           and then Can_Receive (Item)
         loop
            if Current_Phase (Item) = Established and then not Requested
            then
               declare
                  Request : constant String :=
                              "GET / HTTP/1.1" & ASCII.CR & ASCII.LF
                              & "Host: " & Name & ASCII.CR & ASCII.LF
                              & "Connection: close"
                              & ASCII.CR & ASCII.LF
                              & ASCII.CR & ASCII.LF;
                  Data    : Storage_Array (1 .. Request'Length);
               begin
                  for I in Request'Range loop
                     Data (Storage_Offset (I)) :=
                       Character'Pos (Request (I));
                  end loop;
                  Note ("send " & Hex (Data));
                  Send (Item, Data, Output, Last);
                  Put (Output (1 .. Last));
                  Requested := True;
               end;
            end if;

            Sockets.Receive_Socket (Socket, Buffer, Count);
            exit when Count < Buffer'First;

            declare
               Data : Storage_Array (1 .. Storage_Offset (Count));
               Next : Storage_Offset := 1;
               Used : Storage_Count;
            begin
               for I in Data'Range loop
                  Data (I) :=
                    Storage_Element
                      (Buffer (Ada.Streams.Stream_Element_Offset (I)));
               end loop;
               Note ("server " & Hex (Data));

               while Next <= Data'Last
                 and then Current_Phase (Item) in Handshaking | Established
                 and then Can_Receive (Item)
               loop
                  Receive
                    (Item, Data (Next .. Data'Last), Used, Output, Last,
                     Plain, Plain_Last);
                  Next := Next + Used;
                  Put (Output (1 .. Last));
                  if Plain_Last >= Plain'First then
                     Note ("plain " & Hex (Plain (1 .. Plain_Last)));
                     for I in 1 .. Plain_Last loop
                        declare
                           C : constant Character :=
                                 Character'Val (Plain (I));
                        begin
                           if Got = 0 and then Status_Last < Status'Last
                             and then C /= ASCII.CR and then C /= ASCII.LF
                           then
                              Status_Last := Status_Last + 1;
                              Status (Status_Last) := C;
                           elsif C = ASCII.LF then
                              Got := Got + 1;
                           end if;
                        end;
                     end loop;
                  end if;
               end loop;
            end;
         end loop;
      end Exchange;

      ----------
      -- Note --
      ----------

      procedure Note (Line : String) is
      begin
         if Record_To /= "" then
            Ada.Text_IO.Put_Line (Log, Line);
         end if;
      end Note;

      ---------
      -- Put --
      ---------

      procedure Put (Data : Storage_Array) is
         Buffer : Ada.Streams.Stream_Element_Array
                    (1 .. Ada.Streams.Stream_Element_Offset (Data'Length));
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         if Data'Length = 0 then
            return;
         end if;
         for I in Buffer'Range loop
            Buffer (I) :=
              Ada.Streams.Stream_Element
                (Data (Data'First + Storage_Offset (I) - 1));
         end loop;
         Note ("client " & Hex (Data));
         Sockets.Send_Socket (Socket, Buffer, Last);
      end Put;

   begin
      if Record_To /= "" then
         Ada.Text_IO.Create (Log, Ada.Text_IO.Out_File, Record_To);
         Note ("# Recorded by tls_live; see README.");
         Note ("host " & Name);
         Note ("now" & Rose.DER.Seconds'Image (Now));
         Note ("random " & Hex (Random.Client_Random));
         Note ("private " & Hex (Random.Private_Key));
      end if;

      Address.Addr :=
        Sockets.Addresses (Sockets.Get_Host_By_Name (Host_Arg), 1);
      Address.Port := Port;
      Sockets.Create_Socket (Socket);
      Sockets.Connect_Socket (Socket, Address);

      Note ("start");
      Start (Item, Name, Random, Now, True, Output, Last);
      Put (Output (1 .. Last));

      Exchange;

      if Current_Phase (Item) /= Not_Started
        and then Current_Phase (Item) /= Failed
        and then Can_Send (Item)
      then
         Note ("close");
         Close (Item, Output, Last);
         Put (Output (1 .. Last));
      end if;
      Sockets.Close_Socket (Socket);

      case Current_Phase (Item) is
         when Failed =>
            Note ("end failed"
                  & Alert_Description'Image (Error (Item))
                  & (if Error_Was_Sent (Item) then " sent" else " received"));
            Ada.Text_IO.Put_Line
              ("FAIL " & Name & ": alert"
               & Alert_Description'Image (Error (Item))
               & (if Error_Was_Sent (Item) then " sent" else " received")
               & ", certificate "
               & Rose.X509.Paths.Failure'Image
                   (Certificate_Result (Item).Reason));
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
         when others =>
            Note ("end " & Phase'Image (Current_Phase (Item)));
            if Got = 0 then
               Ada.Text_IO.Put_Line
                 ("FAIL " & Name & ": no response, "
                  & Phase'Image (Current_Phase (Item)));
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            else
               Ada.Text_IO.Put_Line
                 ("PASS " & Name & ": " & Status (1 .. Status_Last));
            end if;
      end case;

      if Record_To /= "" then
         Ada.Text_IO.Close (Log);
      end if;
   end;

exception
   when Usage =>
      Ada.Text_IO.Put_Line
        ("usage: tls_live HOST PORT ANCHORS [-name NAME] [-record FILE]"
         & " [-random HEX -private HEX]");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   when E : others =>
      Ada.Text_IO.Put_Line
        ("FAIL " & Ada.Command_Line.Argument (1) & ": "
         & Ada.Exceptions.Exception_Information (E));
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end TLS_Live;
