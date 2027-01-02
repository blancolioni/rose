with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Core.Http_Reader_Client;
with Rose.Core.Http_Writer_Client;

with Rose.Interfaces.Common.Releasable_Removable;
with Rose.Interfaces.Common.Releasable_Removable.Client;

with Rose.Interfaces.Files.Scheme.Client;
with Rose.Interfaces.Files.Scheme.Server;
with Rose.Interfaces.Network.Http.Server;
with Rose.Interfaces.Network.Host;
with Rose.Interfaces.Network.Remote_Hosts;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Service;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Readable.Server;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Transactional_Rewritable;
with Rose.Interfaces.Streams.Transactional_Rewritable.Client;
with Rose.Interfaces.Streams.Writable;
with Rose.Interfaces.Streams.Writable.Client;
with Rose.Interfaces.Streams.Writable.Server;

with Http.URLs;

package body Http_Server is

   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;
   use type Http.URLs.Failure_Kind;

   package Root_Server renames Rose.Interfaces.Network.Http.Server;
   package Scheme_Server renames Rose.Interfaces.Files.Scheme.Server;
   package Readable_Server renames Rose.Interfaces.Streams.Readable.Server;
   package Writable_Server renames Rose.Interfaces.Streams.Writable.Server;

   Context : aliased Rose.Server.Server_Context;

   Create_Signal_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   Random_Cap        : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   Clock_Cap         : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   Launcher          : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
   Writer_Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
   --  What each transfer is launched with: http_reader for a reader, and
   --  http_writer for a target (ADR 0057, section 7). The launchers are
   --  never closed, which would delete the launch caps.

   Last_Reader : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The reader cap that the last Open_Reader returned. The reply took a
   --  copy, and the next Open_Reader deletes this one, so that http keeps
   --  a cap for one transfer at most, and not one for each.

   Last_Target : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The same for the cap that the last Open_Target or Get_Removable
   --  returned: a target, or a removal (ADR 0057, section 8). Each is
   --  one http_writer's, so one slot does for both, and the state that
   --  a new version reads is as it was.

   --  The root object, which init gives out for the HTTP_Service role.

   type Http_Object is
     limited new Root_Server.Http_Interface with null record;

   overriding function Http_Cap
     (Item : in out Http_Object)
      return Rose.Capabilities.Capability
   is (Root_Server.Cap_Of (Context, Item));

   overriding function Get_Scheme
     (Item     : in out Http_Object;
      Hosts    : in out Rose.Interfaces.Network.Remote_Hosts
        .Remote_Hosts_Object'Class;
      Resolver : in out Rose.Interfaces.Network.Resolver
        .Resolver_Object'Class)
      return Rose.Interfaces.Files.Scheme.Scheme_Object'Class;
   --  A new http scheme, which keeps Hosts and Resolver.

   overriding function Get_Secure_Scheme
     (Item     : in out Http_Object;
      Hosts    : in out Rose.Interfaces.Network.Remote_Hosts
        .Remote_Hosts_Object'Class;
      Resolver : in out Rose.Interfaces.Network.Resolver
        .Resolver_Object'Class;
      Anchors  : in out Rose.Interfaces.Streams.Readable
        .Readable_Object'Class)
      return Rose.Interfaces.Files.Scheme.Scheme_Object'Class;
   --  A new https scheme, which keeps Hosts, Resolver and Anchors. Raises
   --  if Anchors is null.

   The_Http : aliased Http_Object;

   --  A scheme, made from one program's Remote_Hosts and Resolver, and,
   --  for https, the trust anchors it was given (ADR 0071, section 3).

   type Scheme_Object is
     limited new Scheme_Server.Scheme_Interface with
      record
         Hosts    : Rose.Capabilities.Capability;
         Resolver : Rose.Capabilities.Capability;
         Anchors  : Rose.Capabilities.Capability;
      end record;

   function Is_Secure (Scheme : Scheme_Object'Class) return Boolean
   is (Scheme.Anchors /= Rose.Capabilities.Null_Capability);
   --  Whether Scheme is https, which only an https scheme has anchors for.

   overriding function Scheme_Cap
     (Item : in out Scheme_Object)
      return Rose.Capabilities.Capability
   is (Scheme_Server.Cap_Of (Context, Item));

   overriding function Get_Readable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   --  The URL object for Reference, which is made the first time that
   --  this scheme is asked for it. Raises if Reference isn't a URL of
   --  this scheme, http or https, if its host doesn't resolve or isn't in
   --  the scheme's Remote_Hosts, or if there is no network.

   overriding function Get_Writable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Streams.Writable.Writable_Object'Class;
   --  The writable URL object for Reference (ADR 0057, section 7), which
   --  is made the first time that this scheme is asked for it. Raises for
   --  the words that Get_Readable raises for.

   overriding function Get_Removable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Common.Releasable_Removable
        .Releasable_Removable_Object'Class;
   --  Launch http_writer for a DELETE of Reference (ADR 0057, section 8;
   --  #1432), and return the removal it serves, whose Remove sends the
   --  DELETE. Raises for the words that Get_Readable raises for. Nothing
   --  is kept for the URL: each removal has a service of its own, which
   --  http_writer holds.

   type Scheme_Access is access all Scheme_Object;

   package Scheme_Vectors is
     new Ada.Containers.Vectors (Positive, Scheme_Access);

   Schemes : Scheme_Vectors.Vector;
   --  Every scheme that has been made, kept for good: a Files.Scheme has
   --  no Release, and a holder's cap can't be taken back.

   --  One URL: a service, and what to ask it for.

   type URL_Object is
     limited new Readable_Server.Readable_Interface with
      record
         Scheme     : Scheme_Access;
         Service    : Rose.Capabilities.Capability;
         Host_Field : Unbounded_String;
         Target     : Unbounded_String;
      end record;

   overriding function Readable_Cap
     (Item : in out URL_Object)
      return Rose.Capabilities.Capability
   is (Readable_Server.Cap_Of (Context, Item));

   overriding function Open_Reader
     (Item : in out URL_Object)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class;
   --  Launch http_reader for one transfer of the URL, and return the
   --  reader it serves. The far end isn't asked until the first read.

   type URL_Access is access all URL_Object;

   package URL_Vectors is
     new Ada.Containers.Vectors (Positive, URL_Access);

   URLs : URL_Vectors.Vector;
   --  Every URL object, kept for good, as the schemes are.

   --  One URL to write: a service, and what to put to it (ADR 0057,
   --  section 7). It is an object of its own, and not the URL object for
   --  reading, so that a holder of one has no way to the other.

   type Writable_URL_Object is
     limited new Writable_Server.Writable_Interface with
      record
         Scheme     : Scheme_Access;
         Service    : Rose.Capabilities.Capability;
         Host_Field : Unbounded_String;
         Target     : Unbounded_String;
      end record;

   overriding function Writable_Cap
     (Item : in out Writable_URL_Object)
      return Rose.Capabilities.Capability
   is (Writable_Server.Cap_Of (Context, Item));

   overriding function Open_Target
     (Item : in out Writable_URL_Object)
      return Rose.Interfaces.Streams.Transactional_Rewritable
        .Transactional_Rewritable_Object'Class;
   --  Launch http_writer for one PUT of the URL, and return the target it
   --  serves. The far end isn't asked until the target is rewritten.

   type Writable_URL_Access is access all Writable_URL_Object;

   package Writable_URL_Vectors is
     new Ada.Containers.Vectors (Positive, Writable_URL_Access);

   Writable_URLs : Writable_URL_Vectors.Vector;
   --  Every writable URL object, kept for good, as the URL objects are.

   function Checked
     (Item      : Scheme_Object'Class;
      Reference : String)
      return Http.URLs.URL;
   --  Reference, parsed. Raises if it isn't a URL of Item's scheme, http
   --  or https, or if there is no network.

   function Service_Of
     (Item      : Scheme_Object'Class;
      Reference : String;
      Parsed    : Http.URLs.URL)
      return Rose.Capabilities.Capability;
   --  The service for Reference's host and port: a name is looked up with
   --  the scheme's resolver, and its address is then given to the
   --  scheme's own Remote_Hosts, as an address is, since the resolver may
   --  reach hosts that the scheme may not. Raises if the host doesn't
   --  resolve or isn't in the scheme's Remote_Hosts.

   procedure Delete (Cap : in out Rose.Capabilities.Capability);
   --  Delete Cap, if it isn't null, and make it null.

   Format : constant Rose.Words.Word_32 := 3;
   --  The version of this server's part of the state (#1094). Format 3
   --  adds the writable URLs and the last target (#1431); Format 2 names
   --  each https scheme's anchors (#1866). Formats 1 and 2 are still
   --  read: Format 1's schemes are http, and neither has writable URLs.

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's.

   package Identifier_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.Objects.Capability_Identifier,
        Rose.Objects."=");

   Http_Id           : Rose.Objects.Capability_Identifier := 0;
   Scheme_Ids        : Identifier_Vectors.Vector;
   URL_Ids           : Identifier_Vectors.Vector;
   Writable_URL_Ids  : Identifier_Vectors.Vector;
   --  The identifiers of Network.HTTP, and of each scheme, URL and
   --  writable URL, in the order of Schemes, URLs and Writable_URLs.

   Last_Reader_Name : constant String := "last reader";
   Last_Target_Name : constant String := "last target";

   function Scheme_Name
     (Index : Positive;
      Cap   : String)
      return String
   is ("scheme" & Positive'Image (Index) & " " & Cap);

   function URL_Name (Index : Positive) return String
   is ("url" & Positive'Image (Index) & " service");

   function Writable_URL_Name (Index : Positive) return String
   is ("writable url" & Positive'Image (Index) & " service");
   --  The names of the caps that the server holds, in the handover's
   --  named caps.

   -------------
   -- Checked --
   -------------

   function Checked
     (Item      : Scheme_Object'Class;
      Reference : String)
      return Http.URLs.URL
   is
      Parsed : constant Http.URLs.URL := Http.URLs.Parse (Reference);
   begin
      if Parsed.Failure /= Http.URLs.None then
         raise Constraint_Error with
           "http: '" & Reference & "': " & Http.URLs.Image (Parsed.Failure);
      elsif Parsed.Secure and then not Is_Secure (Item) then
         raise Constraint_Error with
           "http: '" & Reference & "': an https URL, for the https scheme";
      elsif Is_Secure (Item) and then not Parsed.Secure then
         raise Constraint_Error with
           "http: '" & Reference & "': an http URL, for the http scheme";
      elsif Item.Hosts = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: no network";
      end if;
      return Parsed;
   end Checked;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Reader_Launch   : Rose.Capabilities.Capability;
      Writer_Launch   : Rose.Capabilities.Capability;
      Service         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Create_Signal_Cap := Create_Signal;
      Random_Cap := Random;
      Clock_Cap := Clock;
      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Reader_Launch);
      Rose.Interfaces.Processes.Launch.Client.Open
        (Writer_Launcher, Writer_Launch);

      if Taken_Over then
         Root_Server.Attach (Context, The_Http'Access, Http_Id);
         for Index in 1 .. Schemes.Last_Index loop
            Scheme_Server.Attach
              (Context, Schemes (Index), Scheme_Ids (Index));
         end loop;
         for Index in 1 .. URLs.Last_Index loop
            Readable_Server.Attach (Context, URLs (Index), URL_Ids (Index));
         end loop;
         for Index in 1 .. Writable_URLs.Last_Index loop
            Writable_Server.Attach
              (Context, Writable_URLs (Index), Writable_URL_Ids (Index));
         end loop;
      else
         Root_Server.Attach (Context, The_Http'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Service := The_Http.Http_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------
   -- Delete --
   ------------

   procedure Delete (Cap : in out Rose.Capabilities.Capability) is
   begin
      if Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Cap);
         Cap := Rose.Capabilities.Null_Capability;
      end if;
   end Delete;

   ------------------
   -- Get_Readable --
   ------------------

   overriding function Get_Readable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Streams.Readable.Readable_Object'Class
   is
      Parsed     : constant Http.URLs.URL := Checked (Item, Reference);
      Host_Field : constant String :=
        Http.URLs.Host_Field (Reference, Parsed);
      Target     : constant String := Http.URLs.Target (Reference, Parsed);
      URL        : URL_Access;
   begin
      for Known of URLs loop
         if Known.Scheme = Item'Unchecked_Access
           and then Known.Host_Field = Host_Field
           and then Known.Target = Target
         then
            return Rose.Interfaces.Streams.Readable.Client.From_Cap
              (Known.Readable_Cap);
         end if;
      end loop;

      URL := new URL_Object'
        (Scheme     => Item'Unchecked_Access,
         Service    => Service_Of (Item, Reference, Parsed),
         Host_Field => To_Unbounded_String (Host_Field),
         Target     => To_Unbounded_String (Target));
      Readable_Server.Attach (Context, URL);
      URLs.Append (URL);
      return Rose.Interfaces.Streams.Readable.Client.From_Cap
        (URL.Readable_Cap);
   end Get_Readable;

   -------------------
   -- Get_Removable --
   -------------------

   overriding function Get_Removable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Common.Releasable_Removable
        .Releasable_Removable_Object'Class
   is
      Parsed     : constant Http.URLs.URL := Checked (Item, Reference);
      Service    : Rose.Capabilities.Capability :=
        Service_Of (Item, Reference, Parsed);
      Endpoint   : Rose.Capabilities.Capability;
      Target     : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
      Removable  : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   begin
      Delete (Last_Target);

      --  The DELETE's process is launched against http's own bank, as a
      --  PUT's is.

      Endpoint :=
        Writer_Launcher.Launch_Command (Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         Delete (Service);
         raise Constraint_Error with "http: unable to launch http_writer";
      end if;

      begin
         Rose.Core.Http_Writer_Client.Call
           (Endpoint        => Endpoint,
            Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal   => Create_Signal_Cap,
            Random_Service  => Random_Cap,
            Clock_Service   => Clock_Cap,
            Service         => Service,
            Host            => Http.URLs.Host_Field (Reference, Parsed),
            Path            => Http.URLs.Target (Reference, Parsed),
            Anchors         => Item.Anchors,
            Delete          => True,
            Target          => Target,
            Removable       => Removable);
      exception
         when others =>
            Delete (Endpoint);
            Delete (Service);
            raise;
      end;

      Delete (Endpoint);
      Delete (Service);
      Delete (Target);

      if Removable = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: http_writer gave no removal";
      end if;

      Last_Target := Removable;
      return Rose.Interfaces.Common.Releasable_Removable.Client.From_Cap
        (Removable);
   end Get_Removable;

   ----------------
   -- Get_Scheme --
   ----------------

   overriding function Get_Scheme
     (Item     : in out Http_Object;
      Hosts    : in out Rose.Interfaces.Network.Remote_Hosts
        .Remote_Hosts_Object'Class;
      Resolver : in out Rose.Interfaces.Network.Resolver
        .Resolver_Object'Class)
      return Rose.Interfaces.Files.Scheme.Scheme_Object'Class
   is
      pragma Unreferenced (Item);
      Scheme : constant Scheme_Access :=
        new Scheme_Object'
          (Hosts    => Hosts.Remote_Hosts_Cap,
           Resolver => Resolver.Resolver_Cap,
           Anchors  => Rose.Capabilities.Null_Capability);
   begin
      Scheme_Server.Attach (Context, Scheme);
      Schemes.Append (Scheme);
      return Rose.Interfaces.Files.Scheme.Client.From_Cap
        (Scheme.Scheme_Cap);
   end Get_Scheme;

   -----------------------
   -- Get_Secure_Scheme --
   -----------------------

   overriding function Get_Secure_Scheme
     (Item     : in out Http_Object;
      Hosts    : in out Rose.Interfaces.Network.Remote_Hosts
        .Remote_Hosts_Object'Class;
      Resolver : in out Rose.Interfaces.Network.Resolver
        .Resolver_Object'Class;
      Anchors  : in out Rose.Interfaces.Streams.Readable
        .Readable_Object'Class)
      return Rose.Interfaces.Files.Scheme.Scheme_Object'Class
   is
      pragma Unreferenced (Item);
      Anchors_Cap : constant Rose.Capabilities.Capability :=
        Anchors.Readable_Cap;
   begin
      if Anchors_Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: https needs trust anchors";
      end if;

      declare
         Scheme : constant Scheme_Access :=
           new Scheme_Object'
             (Hosts    => Hosts.Remote_Hosts_Cap,
              Resolver => Resolver.Resolver_Cap,
              Anchors  => Anchors_Cap);
      begin
         Scheme_Server.Attach (Context, Scheme);
         Schemes.Append (Scheme);
         return Rose.Interfaces.Files.Scheme.Client.From_Cap
           (Scheme.Scheme_Cap);
      end;
   end Get_Secure_Scheme;

   ------------------
   -- Get_Writable --
   ------------------

   overriding function Get_Writable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Streams.Writable.Writable_Object'Class
   is
      Parsed     : constant Http.URLs.URL := Checked (Item, Reference);
      Host_Field : constant String :=
        Http.URLs.Host_Field (Reference, Parsed);
      Target     : constant String := Http.URLs.Target (Reference, Parsed);
      URL        : Writable_URL_Access;
   begin
      for Known of Writable_URLs loop
         if Known.Scheme = Item'Unchecked_Access
           and then Known.Host_Field = Host_Field
           and then Known.Target = Target
         then
            return Rose.Interfaces.Streams.Writable.Client.From_Cap
              (Known.Writable_Cap);
         end if;
      end loop;

      URL := new Writable_URL_Object'
        (Scheme     => Item'Unchecked_Access,
         Service    => Service_Of (Item, Reference, Parsed),
         Host_Field => To_Unbounded_String (Host_Field),
         Target     => To_Unbounded_String (Target));
      Writable_Server.Attach (Context, URL);
      Writable_URLs.Append (URL);
      return Rose.Interfaces.Streams.Writable.Client.From_Cap
        (URL.Writable_Cap);
   end Get_Writable;

   -----------------
   -- Open_Reader --
   -----------------

   overriding function Open_Reader
     (Item : in out URL_Object)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class
   is
      Endpoint : Rose.Capabilities.Capability;
      Output   : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   begin
      Delete (Last_Reader);

      --  The transfer's process is launched against http's own bank (ADR
      --  0057, Open questions).

      Endpoint := Launcher.Launch_Command (Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: unable to launch http_reader";
      end if;

      begin
         Rose.Core.Http_Reader_Client.Call
           (Endpoint        => Endpoint,
            Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal   => Create_Signal_Cap,
            Random_Service  => Random_Cap,
            Clock_Service   => Clock_Cap,
            Service         => Item.Service,
            Host            => To_String (Item.Host_Field),
            Path            => To_String (Item.Target),
            Anchors         => Item.Scheme.Anchors,
            Output          => Output);
      exception
         when others =>
            Delete (Endpoint);
            raise;
      end;

      Delete (Endpoint);

      if Output = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: http_reader gave no reader";
      end if;

      Last_Reader := Output;
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Output);
   end Open_Reader;

   -----------------
   -- Open_Target --
   -----------------

   overriding function Open_Target
     (Item : in out Writable_URL_Object)
      return Rose.Interfaces.Streams.Transactional_Rewritable
        .Transactional_Rewritable_Object'Class
   is
      Endpoint  : Rose.Capabilities.Capability;
      Target    : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
      Removable : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   begin
      Delete (Last_Target);

      --  The PUT's process is launched against http's own bank, as a
      --  reader's is (ADR 0057, Open questions).

      Endpoint :=
        Writer_Launcher.Launch_Command (Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: unable to launch http_writer";
      end if;

      begin
         Rose.Core.Http_Writer_Client.Call
           (Endpoint        => Endpoint,
            Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal   => Create_Signal_Cap,
            Random_Service  => Random_Cap,
            Clock_Service   => Clock_Cap,
            Service         => Item.Service,
            Host            => To_String (Item.Host_Field),
            Path            => To_String (Item.Target),
            Anchors         => Item.Scheme.Anchors,
            Target          => Target,
            Removable       => Removable);
      exception
         when others =>
            Delete (Endpoint);
            raise;
      end;

      Delete (Endpoint);
      Delete (Removable);

      if Target = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: http_writer gave no target";
      end if;

      Last_Target := Target;
      return Rose.Interfaces.Streams.Transactional_Rewritable.Client
        .From_Cap (Target);
   end Open_Target;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "http: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Http_Id);

      Natural'Read (Stream, Count);
      for Index in 1 .. Count loop
         declare
            Id : Rose.Objects.Capability_Identifier;
         begin
            Rose.Objects.Capability_Identifier'Read (Stream, Id);
            Scheme_Ids.Append (Id);
            Schemes.Append
              (new Scheme_Object'
                 (Hosts    => Named.Cap (Scheme_Name (Index, "hosts")),
                  Resolver => Named.Cap (Scheme_Name (Index, "resolver")),
                  Anchors  =>
                    (if Version = 1
                     then Rose.Capabilities.Null_Capability
                     else Named.Cap (Scheme_Name (Index, "anchors")))));
         end;
      end loop;

      Natural'Read (Stream, Count);
      for Index in 1 .. Count loop
         declare
            Id     : Rose.Objects.Capability_Identifier;
            Scheme : Natural;
         begin
            Rose.Objects.Capability_Identifier'Read (Stream, Id);
            Natural'Read (Stream, Scheme);
            if Scheme not in 1 .. Schemes.Last_Index then
               raise Rose.Replacement.Bad_State
                 with "http: a URL of no scheme";
            end if;

            declare
               Host_Field : constant String := String'Input (Stream);
               Target     : constant String := String'Input (Stream);
            begin
               URL_Ids.Append (Id);
               URLs.Append
                 (new URL_Object'
                    (Scheme     => Schemes (Scheme),
                     Service    => Named.Cap (URL_Name (Index)),
                     Host_Field => To_Unbounded_String (Host_Field),
                     Target     => To_Unbounded_String (Target)));
            end;
         end;
      end loop;

      if Version >= 3 then
         Natural'Read (Stream, Count);
         for Index in 1 .. Count loop
            declare
               Id     : Rose.Objects.Capability_Identifier;
               Scheme : Natural;
            begin
               Rose.Objects.Capability_Identifier'Read (Stream, Id);
               Natural'Read (Stream, Scheme);
               if Scheme not in 1 .. Schemes.Last_Index then
                  raise Rose.Replacement.Bad_State
                    with "http: a writable URL of no scheme";
               end if;

               declare
                  Host_Field : constant String := String'Input (Stream);
                  Target     : constant String := String'Input (Stream);
               begin
                  Writable_URL_Ids.Append (Id);
                  Writable_URLs.Append
                    (new Writable_URL_Object'
                       (Scheme     => Schemes (Scheme),
                        Service    => Named.Cap (Writable_URL_Name (Index)),
                        Host_Field => To_Unbounded_String (Host_Field),
                        Target     => To_Unbounded_String (Target)));
               end;
            end;
         end loop;
         Last_Target := Named.Cap (Last_Target_Name);
      end if;

      Last_Reader := Named.Cap (Last_Reader_Name);

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Service_Of --
   ----------------

   function Service_Of
     (Item      : Scheme_Object'Class;
      Reference : String;
      Parsed    : Http.URLs.URL)
      return Rose.Capabilities.Capability
   is
      Name     : constant String := Http.URLs.Host (Reference, Parsed);
      Hosts    : Rose.Interfaces.Network.Remote_Hosts.Client
        .Remote_Hosts_Client;
      Address  : Unbounded_String;
      Host_Cap : Rose.Capabilities.Capability;
      Service  : Rose.Capabilities.Capability;
   begin
      if Item.Resolver = Rose.Capabilities.Null_Capability then
         Address := To_Unbounded_String (Name);
      else
         declare
            Resolver : Rose.Interfaces.Network.Resolver.Client
              .Resolver_Client;
         begin
            Rose.Interfaces.Network.Resolver.Client.Open
              (Resolver, Item.Resolver);
            declare
               Found : Rose.Interfaces.Network.Host.Host_Object'Class :=
                 Resolver.Resolve (Name);
            begin
               Address := To_Unbounded_String (Found.Address);
               Host_Cap := Found.Host_Cap;
               Delete (Host_Cap);
            end;
         end;
      end if;

      Rose.Interfaces.Network.Remote_Hosts.Client.Open (Hosts, Item.Hosts);
      declare
         Host : Rose.Interfaces.Network.Host.Host_Object'Class :=
           Hosts.Get_Host (To_String (Address));
      begin
         Host_Cap := Host.Host_Cap;
         declare
            Port_Service : Rose.Interfaces.Network.Service
              .Service_Object'Class := Host.Get_Service (Parsed.Port);
         begin
            Service := Port_Service.Service_Cap;
         end;
         Delete (Host_Cap);
      end;

      return Service;
   end Service_Of;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability);
      --  Name Cap, if it is a cap.

      ---------
      -- Add --
      ---------

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability) is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Named.Add (Name, Cap);
         end if;
      end Add;

   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream, Root_Server.Identifier_Of (Context, The_Http'Access));

      --  Each scheme's identifier, and its caps by name: an https
      --  scheme's anchors too, which make it https.

      Natural'Write (Stream, Natural (Schemes.Length));
      for Index in 1 .. Schemes.Last_Index loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Scheme_Server.Identifier_Of (Context, Schemes (Index)));
         Add (Scheme_Name (Index, "hosts"), Schemes (Index).Hosts);
         Add (Scheme_Name (Index, "resolver"), Schemes (Index).Resolver);
         Add (Scheme_Name (Index, "anchors"), Schemes (Index).Anchors);
      end loop;

      --  Each URL's identifier, the index of its scheme, its host field
      --  and its target, and its service by name.

      Natural'Write (Stream, Natural (URLs.Length));
      for Index in 1 .. URLs.Last_Index loop
         declare
            URL    : constant URL_Access := URLs (Index);
            Scheme : Natural := 0;
         begin
            for S in 1 .. Schemes.Last_Index loop
               if Schemes (S) = URL.Scheme then
                  Scheme := S;
               end if;
            end loop;

            Rose.Objects.Capability_Identifier'Write
              (Stream, Readable_Server.Identifier_Of (Context, URL));
            Natural'Write (Stream, Scheme);
            String'Output (Stream, To_String (URL.Host_Field));
            String'Output (Stream, To_String (URL.Target));
            Add (URL_Name (Index), URL.Service);
         end;
      end loop;

      --  Each writable URL, as each URL (#1431).

      Natural'Write (Stream, Natural (Writable_URLs.Length));
      for Index in 1 .. Writable_URLs.Last_Index loop
         declare
            URL    : constant Writable_URL_Access := Writable_URLs (Index);
            Scheme : Natural := 0;
         begin
            for S in 1 .. Schemes.Last_Index loop
               if Schemes (S) = URL.Scheme then
                  Scheme := S;
               end if;
            end loop;

            Rose.Objects.Capability_Identifier'Write
              (Stream, Writable_Server.Identifier_Of (Context, URL));
            Natural'Write (Stream, Scheme);
            String'Output (Stream, To_String (URL.Host_Field));
            String'Output (Stream, To_String (URL.Target));
            Add (Writable_URL_Name (Index), URL.Service);
         end;
      end loop;
      Add (Last_Target_Name, Last_Target);

      Add (Last_Reader_Name, Last_Reader);
   end Write_State;

end Http_Server;
