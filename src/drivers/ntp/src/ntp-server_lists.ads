with NTP.Polling;

package NTP.Server_Lists with Pure is

   --  The default list of time servers, //library/rose-core/ntp-servers
   --  (ADR 0072, section 5; #1884): the servers that ntp asks after the
   --  network's, always. Tested on the host.
   --
   --  The file is text, a server's name a line. A # starts a comment,
   --  which runs to the end of its line. Spaces, tabs and a carriage
   --  return around a name are left out, and so are blank lines. A line
   --  with more than one word, or a name too long for NTP.Polling, isn't
   --  a name, and is left out too.

   Max_Size : constant := 4096;
   --  The most of the file that ntp reads: enough for many more names
   --  than it asks.

   procedure Parse
     (Text  : String;
      Names : out NTP.Polling.Name_Array;
      Count : out Natural)
     with Post => Count <= Names'Length;
   --  The names of Text, in its order, in the first Count elements of
   --  Names, which hold as many as there is room for. The rest are
   --  left out.

end NTP.Server_Lists;
