with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with Rose.Server;
with Rose.System_Calls;

with Rose.Core.Http_Reader_Client;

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

with Http.URLs;

package body Http_Server is

   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;
   use type Http.URLs.Failure_Kind;

   package Root_Server renames Rose.Interfaces.Network.Http.Server;
   package Scheme_Server renames Rose.Interfaces.Files.Scheme.Server;
   package Readable_Server renames Rose.Interfaces.Streams.Readable.Server;

   Context : aliased Rose.Server.Server_Context;

   Create_Signal_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   Launcher          : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
   --  What each transfer is launched with. The launcher is never closed,
   --  which would delete the launch cap.

   Last_Reader : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The reader cap that the last Open_Reader returned. The reply took a
   --  copy, and the next Open_Reader deletes this one, so that http keeps
   --  a cap for one transfer at most, and not one for each.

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
   --  A new scheme, which keeps Hosts and Resolver.

   The_Http : aliased Http_Object;

   --  A scheme, made from one program's Remote_Hosts and Resolver.

   type Scheme_Object is
     limited new Scheme_Server.Scheme_Interface with
      record
         Hosts    : Rose.Capabilities.Capability;
         Resolver : Rose.Capabilities.Capability;
      end record;

   overriding function Scheme_Cap
     (Item : in out Scheme_Object)
      return Rose.Capabilities.Capability
   is (Scheme_Server.Cap_Of (Context, Item));

   overriding function Get_Readable
     (Item      : in out Scheme_Object;
      Reference : String)
      return Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   --  The URL object for Reference, which is made the first time that
   --  this scheme is asked for it. Raises if Reference isn't an http URL,
   --  if its host doesn't resolve or isn't in the scheme's Remote_Hosts,
   --  or if there is no network.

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

   procedure Delete (Cap : in out Rose.Capabilities.Capability);
   --  Delete Cap, if it isn't null, and make it null.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Reader_Launch : Rose.Capabilities.Capability;
      Service       : out Rose.Capabilities.Capability)
   is
   begin
      Create_Signal_Cap := Create_Signal;
      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Reader_Launch);
      Root_Server.Attach (Context, The_Http'Access);
      Service := The_Http.Http_Cap;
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
      Parsed : constant Http.URLs.URL := Http.URLs.Parse (Reference);
   begin
      if Parsed.Failure /= Http.URLs.None then
         raise Constraint_Error with
           "http: '" & Reference & "': " & Http.URLs.Image (Parsed.Failure);
      elsif Item.Hosts = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "http: no network";
      end if;

      declare
         Host_Field : constant String :=
           Http.URLs.Host_Field (Reference, Parsed);
         Target     : constant String :=
           Http.URLs.Target (Reference, Parsed);
         Name       : constant String := Http.URLs.Host (Reference, Parsed);
         Hosts      : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client;
         Address    : Unbounded_String;
         Host_Cap   : Rose.Capabilities.Capability;
         Service    : Rose.Capabilities.Capability;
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

         --  A name is looked up with the resolver, and its address is then
         --  given to the scheme's own Remote_Hosts, as an address is: the
         --  resolver may reach hosts that the scheme may not.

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

         URL := new URL_Object'
           (Scheme     => Item'Unchecked_Access,
            Service    => Service,
            Host_Field => To_Unbounded_String (Host_Field),
            Target     => To_Unbounded_String (Target));
         Readable_Server.Attach (Context, URL);
         URLs.Append (URL);
         return Rose.Interfaces.Streams.Readable.Client.From_Cap
           (URL.Readable_Cap);
      end;
   end Get_Readable;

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
           Resolver => Resolver.Resolver_Cap);
   begin
      Scheme_Server.Attach (Context, Scheme);
      Schemes.Append (Scheme);
      return Rose.Interfaces.Files.Scheme.Client.From_Cap
        (Scheme.Scheme_Cap);
   end Get_Scheme;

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
            Service         => Item.Service,
            Host            => To_String (Item.Host_Field),
            Path            => To_String (Item.Target),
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

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Http_Server;
