package Http.URLs is

   pragma Pure;

   --  The URLs of the http and https schemes (ADR 0057, section 5; ADR
   --  0071, section 3):
   --
   --     http://HOST[:PORT][PATH][?QUERY][#FRAGMENT]
   --     https://HOST[:PORT][PATH][?QUERY][#FRAGMENT]
   --
   --  The scheme is compared without regard to case (RFC 3986, section
   --  3.1). HOST is an address or a name, the port defaults to 80 for
   --  http and 443 for https (RFC 9110, sections 4.2.1 and 4.2.2), and
   --  the request target is the path and the query, or "/" if both are
   --  empty. The fragment is dropped, as a client never sends one.

   type Failure_Kind is
     (None,
      Not_Http,
      Has_User_Info,
      Bad_Host,
      Bad_Port,
      Bad_Path);
   --  Why a URL was refused. Not_Http: it doesn't start with "http://"
   --  or "https://".
   --  Has_User_Info: it has a user name before the host, which is never
   --  sent. Bad_Host: the host is empty, or isn't letters, digits, "-"
   --  and ".". Bad_Port: the port isn't a number from 1 to 65535.
   --  Bad_Path: the path or the query has a space or a control character.

   function Default_Port (Secure : Boolean) return Positive
   is (if Secure then 443 else 80);
   --  The port of a URL that names none.

   type URL is
      record
         Failure    : Failure_Kind := None;
         Secure     : Boolean := False;
         Host_First : Positive := 1;
         Host_Last  : Natural := 0;
         Auth_Last  : Natural := 0;
         Port       : Natural := 80;
         Path_First : Positive := 1;
         Path_Last  : Natural := 0;
      end record;
   --  Where the parts are in the reference that was parsed, if Failure is
   --  None. Secure is True for an https URL, and Port is the URL's, or
   --  its scheme's default. The host is Host_First .. Host_Last, and the
   --  authority, the host and the port as written, Host_First ..
   --  Auth_Last. The path and the query are Path_First .. Path_Last,
   --  which is empty if both are.

   function Parse (Reference : String) return URL;
   --  The parts of Reference.

   function Host (Reference : String; Item : URL) return String
   is (Reference (Item.Host_First .. Item.Host_Last))
     with Pre => Item.Failure = None;
   --  The host, to resolve.

   function Host_Field (Reference : String; Item : URL) return String
   is (if Item.Port = Default_Port (Item.Secure)
       then Reference (Item.Host_First .. Item.Host_Last)
       else Reference (Item.Host_First .. Item.Auth_Last))
     with Pre => Item.Failure = None;
   --  The Host field of the request: the host, and the port if it isn't
   --  the scheme's default (RFC 9110, section 7.2).

   function Target (Reference : String; Item : URL) return String
   is (if Item.Path_First > Item.Path_Last
       then "/"
       elsif Reference (Item.Path_First) = '?'
       then "/" & Reference (Item.Path_First .. Item.Path_Last)
       else Reference (Item.Path_First .. Item.Path_Last))
     with Pre => Item.Failure = None;
   --  The request target: the path and the query, with "/" for an empty
   --  path (RFC 9112, section 3.2.1).

   function Image (Failure : Failure_Kind) return String;
   --  Failure, in words, for an error.

end Http.URLs;
