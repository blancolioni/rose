with NTP.Polling;

package NTP.Server_Lists with Pure is

   --  The lists of time servers (ADR 0072, section 5): the default list,
   --  //library/rose-core/ntp-servers (#1884), and the administrator's,
   --  //library/rose-core/settings/ntp-servers (#1885), which replaces
   --  it. ntp asks their servers after the network's, always. Tested on
   --  the host.
   --
   --  A list is text, a server a line. A # starts a comment, which runs
   --  to the end of its line. Spaces, tabs and a carriage return around
   --  a server are left out, and so are blank lines. A server is a name
   --  or an address, which may be followed by a colon and a port, as
   --  10.0.2.2:41231; without one, it is NTP's port, 123. A line that
   --  isn't a server, such as one of two words, a name too long for
   --  NTP.Polling, or a port that isn't from 1 to 65535, is left out.

   Max_Size : constant := 4096;
   --  The most of a list that ntp reads: enough for many more servers
   --  than it asks.

   NTP_Port : constant := 123;

   subtype Port_Number is Natural range 1 .. 65_535;

   function Is_Server (Item : String) return Boolean;
   --  Item is a server as a list gives one: a name or address, with no
   --  space, tab or #, and at most one colon, which a port follows, all
   --  of it no longer than NTP.Polling.Max_Name_Length.

   function Host (Item : String) return String
     with Pre => Is_Server (Item);
   --  The name or address of the server Item, without its port.

   function Port (Item : String) return Port_Number
     with Pre => Is_Server (Item);
   --  The port of the server Item, or NTP_Port if it gives none.

   procedure Parse
     (Text  : String;
      Names : out NTP.Polling.Name_Array;
      Count : out Natural)
     with Post => Count <= Names'Length;
   --  The servers of Text, in its order, in the first Count elements of
   --  Names, which hold as many as there is room for. The rest are
   --  left out.

   function Whole_Lines (Text : String) return String;
   --  Text up to and including its last line feed: what is left of a
   --  list that was cut at Max_Size, without a last line that may have
   --  been cut short. "" if Text has no line feed.

   function First_Bad_Line (Text : String) return Natural;
   --  The number of the first line of Text, from 1, that is neither
   --  blank, nor only a comment, nor a server; 0 if there is none.

end NTP.Server_Lists;
