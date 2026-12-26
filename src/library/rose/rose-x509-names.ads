package Rose.X509.Names
  with Pure, SPARK_Mode
is

   --  Matching a host name against a certificate (RFC 6125, #1862, ADR
   --  0071): against the DNS names of its subjectAltName only, never its
   --  common name, so a certificate without them matches no host.
   --
   --  Names are compared as ASCII, without regard to case; the host may end
   --  with one dot, which is ignored. A name may start with a wildcard, the
   --  whole of its leftmost label, as in *.example.org, which stands for
   --  exactly one label: it matches a.example.org, but not example.org or
   --  a.b.example.org. A wildcard with fewer than two labels after it, such
   --  as *.org, or a part of a label, as in f*.example.org, matches
   --  nothing.
   --
   --  A host is letters, digits, hyphens and dots, in labels of 1 to 63
   --  characters, 253 in all. An IP address matches no name: the last
   --  label of a host can't be all digits.

   Max_Host_Length : constant := 253;

   function Is_Valid_Host (Host : String) return Boolean
     with Pre => Host'Last < Integer'Last;
   --  True if Host, without one trailing dot, is a host name as above.

   function Matches_Name
     (Name : Storage_Array;
      Host : String)
      return Boolean
     with Pre => Name'Last < Rose.DER.Max_Offset
                   and then Name'First > -Rose.DER.Max_Offset
                   and then Host'Last < Integer'Last;
   --  True if Host is a valid host that the DNS name Name, the bytes of a
   --  certificate's dNSName, stands for.

   function Matches_Host
     (Data : Storage_Array;
      Cert : Certificate;
      Host : String)
      return Boolean
     with Pre => Is_Within (Data) and then Host'Last < Integer'Last;
   --  True if one of the DNS names of Cert, decoded from Data, matches
   --  Host.

end Rose.X509.Names;
