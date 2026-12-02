with Interfaces;

package DNS.Messages is

   pragma Pure;

   --  DNS messages (RFC 1035, 4.1): queries for a name's address (an A
   --  record), and the answers to them. An answer comes from the network,
   --  so Parse copes with any input: every length and pointer is checked
   --  before it is followed.

   use type Net.Index;

   Header_Size : constant := 12;

   Max_Message_Size : constant := 512;
   --  The longest message over UDP (RFC 1035, 4.2.1). A longer answer is
   --  truncated by the server, and has the TC flag.

   Max_Pointers : constant := 16;
   --  The compression pointers followed in one name. A message whose
   --  pointers loop is refused once it has followed this many.

   Max_Aliases : constant := 8;
   --  The CNAME records followed from the name asked for to the name
   --  whose address the answer gives.

   function Query_Size (Name : Name_Text) return Index
   is (Header_Size + Index (Name.Length) + 2 + 4);
   --  The size of a query for Name: the header, the name as labels with
   --  the root's empty label, and the question's type and class.

   procedure Put_Query
     (Data : out Octets;
      Id   : Interfaces.Unsigned_16;
      Name : Name_Text)
     with Pre => Name.Length > 0
                 and then Data'Length = Query_Size (Name);
   --  A standard query, with recursion desired, for the address of Name.

   type Answer_Kind is
     (Malformed,       --  Not a well-formed answer.
      Other_Query,     --  An answer to some other query: another
                       --  identifier, or another question.
      Address,         --  The name's address.
      No_Such_Name,    --  The name doesn't exist (NXDOMAIN).
      No_Address,      --  The name exists, but has no address.
      Server_Failure); --  Any other error, or a truncated answer.

   type Answer is
      record
         Kind    : Answer_Kind := Malformed;
         Address : IPv4_Address := 0;
         TTL     : Interfaces.Unsigned_32 := 0;
         --  For Address: the seconds it may be kept, the least time to
         --  live of the address and of the aliases that led to it.
      end record;

   function Parse
     (Data : Octets;
      Id   : Interfaces.Unsigned_16;
      Name : Name_Text)
      return Answer;
   --  Read Data as the answer to the query Id for Name. It is an answer
   --  to that query only if it has its identifier and asks its question,
   --  the name compared without regard to case. The address is that of
   --  the first A record for Name, or for the name that its CNAME
   --  records lead to, up to Max_Aliases of them.

   procedure Read_Name
     (Data     : Octets;
      At_Index : Index;
      Name     : out Name_Text;
      Next     : out Index;
      Valid    : out Boolean);
   --  The name at At_Index in Data, which may end in a compression
   --  pointer, and the index after it. Valid is False if it runs off
   --  the end of Data, follows more than Max_Pointers pointers, is too
   --  long, or has a label with a dot in it or a reserved label type.

end DNS.Messages;
