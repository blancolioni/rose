with Ada.Streams;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Command_Line;

with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Network.Connection.Client;
with Rose.Interfaces.Network.Listener.Client;
with Rose.Interfaces.Network.Local_Port.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Reader.Client;

with Http.Messages;
with Http.Requests;
with Http.Responses;

with Serve_Packages;
with Serve_Status;

procedure Rose.Core.Serve
  (Local_Ports_Service       : in out
     Rose.Interfaces.Network.Local_Ports.Local_Ports_Object'Class;
   System_Statistics_Service : in out
     Rose.Interfaces.Processes.System_Statistics
       .System_Statistics_Object'Class;
   User_Observer_Service     : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   Installed_Service         : in out
     Rose.Interfaces.Packages.Installed.Installed_Object'Class;
   Directory                 : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Port                      : Natural := 80)
is
   use Ada.Streams;
   use type Http.Requests.Failure_Kind;
   use type Http.Requests.Method_Kind;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Connection_Clients renames
     Rose.Interfaces.Network.Connection.Client;
   package Directory_Clients renames
     Rose.Interfaces.Files.Directory.Client;
   package File_Clients renames Rose.Interfaces.Files.File.Client;
   package Listener_Clients renames Rose.Interfaces.Network.Listener.Client;
   package Local_Port_Clients renames
     Rose.Interfaces.Network.Local_Port.Client;
   package Reader_Clients renames
     Rose.Interfaces.Streams.Releasable_Reader.Client;

   subtype Connection_Class is
     Rose.Interfaces.Network.Connection.Connection_Object'Class;
   subtype Directory_Class is
     Rose.Interfaces.Files.Directory.Directory_Object'Class;

   Chunk_Size : constant := 4_096;
   --  The most serve writes to a connection at once. Net holds a write
   --  until it fits in the send buffer, of 8K, and refuses one that is
   --  longer than that.

   Max_Accept_Failures : constant := 8;
   --  How many Accept_Connection calls can fail in a row before serve
   --  gives up. One fails when a restore ends the call that was waiting
   --  (ADR 0007, section 6), and the listener goes on: more than a few
   --  in a row means that it is no use.

   Status_Path   : constant String := "/status";
   Packages_Path : constant String := "/packages";
   --  The pages that serve builds, which never come from Directory.

   Index_Name : constant String := "index.html";

   procedure Answer (Connection : in out Connection_Class);
   --  Read a request from Connection, and answer it. Invocation_Error
   --  from Connection means that the client has gone.

   procedure Close_Connection (Connection : in out Connection_Class);
   --  Release Connection, which sends what is buffered and then closes
   --  it, and delete serve's caps for it, whether or not the release
   --  succeeds.

   procedure Send (Connection : in out Connection_Class; Text : String);
   --  Write Text to Connection, in pieces of at most Chunk_Size.

   procedure Send_Page
     (Connection : in out Connection_Class;
      Page       : String;
      Is_Head    : Boolean);
   --  Send Page, a page that serve builds, as HTML that is not to be
   --  cached, unless Is_Head.

   function Installed_At (Position : Positive) return String;
   function Need_At (Position : Positive) return String;
   --  Installed_Service's, with Serve_Packages.Read_Error for a call that
   --  fails.

   function Packages_Page is
     new Serve_Packages.Page (Installed_At, Need_At);

   procedure Send_Error
     (Connection : in out Connection_Class;
      Status     : Natural;
      Detail     : String;
      Is_Head    : Boolean;
      Fields     : String := "");
   --  Send a response with Status, and an HTML page that says Detail,
   --  unless Is_Head.

   procedure Send_File
     (Connection : in out Connection_Class;
      Within     : in out Directory_Class;
      Index      : Positive;
      Name       : String;
      Is_Head    : Boolean);
   --  Send the ordinary file at Index in Within, whose name is Name, and
   --  its contents unless Is_Head.

   procedure Serve_Path
     (Connection : in out Connection_Class;
      Within     : in out Directory_Class;
      Rest       : String;
      Is_Head    : Boolean);
   --  Send what the path Rest names, relative to Within: a file, the
   --  index of a directory if Rest is empty, or a redirection if it names
   --  a directory without the "/" after it. Rest has been through
   --  Http.Requests, so its segments are neither empty, ".", nor "..".

   ------------
   -- Answer --
   ------------

   procedure Answer (Connection : in out Connection_Class) is
      Head      : Stream_Element_Array (1 .. Http.Messages.Max_Head_Size);
      Last      : Stream_Element_Offset := 0;
      Chunk     : Stream_Element_Array (1 .. 1_024);
      Got       : Stream_Element_Offset;
      Head_Last : Stream_Element_Offset := 0;
   begin
      loop
         Connection.Read (Chunk, Got);

         --  The client closed its side before a whole head.

         if Got < Chunk'First then
            return;
         end if;

         if Last + Got > Head'Last then
            Send_Error (Connection, 431, "", Is_Head => False);
            return;
         end if;

         Head (Last + 1 .. Last + Got) := Chunk (1 .. Got);
         Last := Last + Got;
         Head_Last := Http.Messages.Head_End (Head (1 .. Last));
         exit when Head_Last >= Head'First;
      end loop;

      declare
         Request : constant Http.Requests.Request :=
           Http.Requests.Parse (Head (1 .. Head_Last));
         Is_Head : constant Boolean :=
           Request.Method = Http.Requests.Head;
         Path    : constant String := Http.Requests.Path (Request);
      begin
         case Request.Failure is
            when Http.Requests.None =>
               null;
            when Http.Requests.Bad_Version =>
               Send_Error
                 (Connection, 505, Http.Requests.Image (Request.Failure),
                  Is_Head);
               return;
            when others =>
               Send_Error
                 (Connection, 400, Http.Requests.Image (Request.Failure),
                  Is_Head);
               return;
         end case;

         if Request.Method = Http.Requests.Other then
            Send_Error
              (Connection, 405, "serve answers only GET and HEAD.",
               Is_Head => False,
               Fields  => Http.Responses.Field ("Allow", "GET, HEAD"));
         elsif Path = Status_Path then
            Send_Page
              (Connection,
               Serve_Status.Page
                 (System_Statistics_Service, User_Observer_Service),
               Is_Head);
         elsif Path = Packages_Path then
            Send_Page (Connection, Packages_Page, Is_Head);
         else
            Serve_Path
              (Connection, Directory, Path (Path'First + 1 .. Path'Last),
               Is_Head);
         end if;
      end;
   end Answer;

   ----------------------
   -- Close_Connection --
   ----------------------

   procedure Close_Connection (Connection : in out Connection_Class) is
   begin
      begin
         Connection.Release;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>

            --  Net has already closed it: after a restore, every call
            --  but Release fails. Either way the caps go.

            null;
      end;

      --  Forget, not Close: Close would release the connection again,
      --  and once net has released it, it has detached it and taken
      --  back its caps, so that second Release fails and Close raises
      --  before it deletes any of serve's caps (#1923).

      Connection_Clients.Forget
        (Connection_Clients.Connection_Client (Connection));
   end Close_Connection;

   ------------------
   -- Installed_At --
   ------------------

   function Installed_At (Position : Positive) return String is
   begin
      return Installed_Service.Installed_At (Position);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Serve_Packages.Read_Error;
   end Installed_At;

   -------------
   -- Need_At --
   -------------

   function Need_At (Position : Positive) return String is
   begin
      return Installed_Service.Need_At (Position);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Serve_Packages.Read_Error;
   end Need_At;

   ----------
   -- Send --
   ----------

   procedure Send (Connection : in out Connection_Class; Text : String) is
      First : Natural := Text'First;
   begin
      while First <= Text'Last loop
         declare
            Last  : constant Natural :=
              Natural'Min (Text'Last, First + Chunk_Size - 1);
            Piece : Stream_Element_Array
              (1 .. Stream_Element_Offset (Last - First + 1));
         begin
            for I in Piece'Range loop
               Piece (I) :=
                 Character'Pos (Text (First + Natural (I) - 1));
            end loop;
            Connection.Write (Piece);
            First := Last + 1;
         end;
      end loop;
   end Send;

   ----------------
   -- Send_Error --
   ----------------

   procedure Send_Error
     (Connection : in out Connection_Class;
      Status     : Natural;
      Detail     : String;
      Is_Head    : Boolean;
      Fields     : String := "")
   is
      Page : constant String := Http.Responses.Error_Page (Status, Detail);
   begin
      Send
        (Connection,
         Http.Responses.Head
           (Status, "text/html; charset=utf-8",
            Stream_Element_Count (Page'Length), Fields));
      if not Is_Head then
         Send (Connection, Page);
      end if;
   end Send_Error;

   ---------------
   -- Send_File --
   ---------------

   procedure Send_File
     (Connection : in out Connection_Class;
      Within     : in out Directory_Class;
      Index      : Positive;
      Name       : String;
      Is_Head    : Boolean)
   is
      Size : constant System.Storage_Elements.Storage_Count :=
        Within.Entry_Size (Index);
   begin
      Send
        (Connection,
         Http.Responses.Head
           (200, Http.Responses.Content_Type (Name),
            Stream_Element_Count (Size)));

      if Is_Head then
         return;
      end if;

      declare
         File : Rose.Interfaces.Files.File.File_Object'Class :=
           Within.Get_Ordinary_File (Index);
      begin
         declare
            Reader : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
            Buffer : Stream_Element_Array (1 .. Chunk_Size);
            Got    : Stream_Element_Offset;
            Left   : Stream_Element_Count := Stream_Element_Count (Size);

            procedure Close_Reader;
            --  Release the reader, and delete serve's caps for it,
            --  whether or not the release succeeds. Forget, not Close,
            --  as in Close_Connection: Close would release it again.

            ------------------
            -- Close_Reader --
            ------------------

            procedure Close_Reader is
            begin
               begin
                  Reader.Release;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;
               Reader_Clients.Forget
                 (Reader_Clients.Releasable_Reader_Client (Reader));
            end Close_Reader;

         begin

            --  No more than the Content-Length that was sent: a file that
            --  has grown since is cut short, and one that has shrunk ends
            --  the response early, which the client sees as a short body.

            while Left > 0 loop
               Reader.Read (Buffer, Got);
               exit when Got < Buffer'First;
               declare
                  Count : constant Stream_Element_Offset :=
                    Stream_Element_Offset'Min (Got, Left);
               begin
                  Connection.Write (Buffer (1 .. Count));
                  Left := Left - Count;
               end;
            end loop;
            Close_Reader;
         exception
            when others =>
               Close_Reader;
               raise;
         end;
         File_Clients.Close (File_Clients.File_Client (File));

      --  This handler closes the file also when Open_Reader raises.

      exception
         when others =>
            File_Clients.Close (File_Clients.File_Client (File));
            raise;
      end;
   end Send_File;

   ---------------
   -- Send_Page --
   ---------------

   procedure Send_Page
     (Connection : in out Connection_Class;
      Page       : String;
      Is_Head    : Boolean)
   is
   begin
      Send
        (Connection,
         Http.Responses.Head
           (200, "text/html; charset=utf-8",
            Stream_Element_Count (Page'Length),
            Http.Responses.Field ("Cache-Control", "no-store")));
      if not Is_Head then
         Send (Connection, Page);
      end if;
   end Send_Page;

   ----------------
   -- Serve_Path --
   ----------------

   procedure Serve_Path
     (Connection : in out Connection_Class;
      Within     : in out Directory_Class;
      Rest       : String;
      Is_Head    : Boolean)
   is
      Slash : Natural := 0;
   begin
      for I in Rest'Range loop
         if Rest (I) = '/' then
            Slash := I;
            exit;
         end if;
      end loop;

      if Rest'Length = 0 then

         --  A directory's index.

         declare
            Index : constant Natural := Within.Find_Entry (Index_Name);
         begin
            if Index = 0
              or else Within.Entry_File_Kind (Index)
                        /= Rose.Interfaces.Files.Directory.Ordinary_File
            then
               Send_Error (Connection, 404, "", Is_Head);
            else
               Send_File (Connection, Within, Index, Index_Name, Is_Head);
            end if;
         end;

      elsif Slash = 0 then

         --  The last segment: a file, or a directory without its "/".
         --  The Location is relative, so that it is right under any path
         --  that a proxy puts serve at.

         declare
            Index : constant Natural := Within.Find_Entry (Rest);
         begin
            if Index = 0 then
               Send_Error (Connection, 404, "", Is_Head);
            else
               case Within.Entry_File_Kind (Index) is
                  when Rose.Interfaces.Files.Directory.Ordinary_File =>
                     Send_File (Connection, Within, Index, Rest, Is_Head);
                  when Rose.Interfaces.Files.Directory.Directory =>
                     Send_Error
                       (Connection, 301, "", Is_Head,
                        Http.Responses.Field
                          ("Location",
                           Http.Responses.Encode_Segment (Rest) & "/"));
                  when Rose.Interfaces.Files.Directory.Special_File =>
                     Send_Error (Connection, 404, "", Is_Head);
               end case;
            end if;
         end;

      else

         --  A directory on the way.

         declare
            Name  : constant String := Rest (Rest'First .. Slash - 1);
            Index : constant Natural := Within.Find_Entry (Name);
         begin
            if Index = 0
              or else Within.Entry_File_Kind (Index)
                        /= Rose.Interfaces.Files.Directory.Directory
            then
               Send_Error (Connection, 404, "", Is_Head);
               return;
            end if;

            declare
               Inner : Directory_Class := Within.Get_Directory (Index);
            begin
               Serve_Path
                 (Connection, Inner, Rest (Slash + 1 .. Rest'Last), Is_Head);
               Directory_Clients.Close
                 (Directory_Clients.Directory_Client (Inner));
            exception
               when others =>
                  Directory_Clients.Close
                    (Directory_Clients.Directory_Client (Inner));
                  raise;
            end;
         end;
      end if;
   end Serve_Path;

   Failures : Natural := 0;

begin
   declare
      Local_Port : Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class
        := Local_Ports_Service.Get_Local_Port (Port);
      Listener   : Rose.Interfaces.Network.Listener.Listener_Object'Class :=
        Local_Port.Listen;
   begin

      --  The port is only needed to listen. The listener is kept for
      --  good: releasing it would stop listening.

      Local_Port_Clients.Close
        (Local_Port_Clients.Local_Port_Client (Local_Port));

      Ada.Text_IO.Put_Line ("serve: listening on port" & Port'Image);
      Ada.Text_IO.Flush;

      loop
         begin
            declare
               Connection : Connection_Class :=
                 Listener.Accept_Connection;
            begin
               Failures := 0;
               begin
                  Answer (Connection);
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>

                     --  The client has gone, or net has reset the
                     --  connection: there is no one to answer.

                     null;
               end;
               Close_Connection (Connection);
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Failures := Failures + 1;
               if Failures >= Max_Accept_Failures then
                  Listener_Clients.Close
                    (Listener_Clients.Listener_Client (Listener));
                  raise Rose.Command_Line.Command_Failed
                    with "the listener on port" & Port'Image
                    & " has stopped working";
               end if;
         end;
      end loop;
   end;
exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      raise Rose.Command_Line.Command_Failed
        with "cannot listen on port" & Port'Image;
end Rose.Core.Serve;
