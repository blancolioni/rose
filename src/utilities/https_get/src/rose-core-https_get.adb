with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with Rose.Interfaces.Files.Scheme;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Releasable_Reader;

procedure Rose.Core.Https_Get
  (Http_Service         : in out
     Rose.Interfaces.Network.Http.Http_Object'Class;
   Remote_Hosts_Service : in out
     Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   Resolver_Service     : in out
     Rose.Interfaces.Network.Resolver.Resolver_Object'Class;
   Anchors              : in out
     Rose.Interfaces.Files.File.File_Object'Class;
   URL                  : String)
is
   use type Ada.Streams.Stream_Element;
   use type Ada.Streams.Stream_Element_Offset;

   At_Line_Start : Boolean := True;
   --  Whether the last character written ended a line, or nothing has
   --  been written.

begin

   --  A file is a Streams.Readable (ADR 0042), which each transfer reads
   --  for itself.

   declare
      Scheme   : Rose.Interfaces.Files.Scheme.Scheme_Object'Class :=
        Http_Service.Get_Secure_Scheme
          (Remote_Hosts_Service, Resolver_Service, Anchors);
      Readable : Rose.Interfaces.Streams.Readable.Readable_Object'Class :=
        Scheme.Get_Readable (URL);
      Reader   : Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class := Readable.Open_Reader;
   begin
      loop
         declare
            Buffer : Ada.Streams.Stream_Element_Array (1 .. 1024);
            Last   : Ada.Streams.Stream_Element_Offset;
         begin
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            for Element of Buffer (Buffer'First .. Last) loop
               if Element = 10 then
                  Ada.Text_IO.New_Line;
                  At_Line_Start := True;
               else
                  Ada.Text_IO.Put (Character'Val (Element));
                  At_Line_Start := False;
               end if;
            end loop;
         end;
      end loop;
      Reader.Release;
   end;

exception
   when E : Rose.Interfaces.Objects.Invocation_Error | Constraint_Error =>

      --  The reason, as the call that failed gives it, such as
      --  "Streams.Releasable_Reader.Read: http_reader: the certificate has
      --  expired", on a line of its own, where the generated main's
      --  "https_get: " before it would push more of it past the console's
      --  width. The server's part is cut to 32 bytes on i686 and 64 on
      --  x86_64 (#2184).

      if not At_Line_Start then
         Ada.Text_IO.New_Line;
      end if;
      Ada.Text_IO.Put_Line (Ada.Exceptions.Exception_Message (E));
      Ada.Text_IO.Put_Line ("https_get: failed");
end Rose.Core.Https_Get;
