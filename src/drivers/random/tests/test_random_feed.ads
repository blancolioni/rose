with System.Storage_Elements;

package Test_Random_Feed is

   --  A source for Rose.Random that gives the bytes it is given, for the
   --  tests of Fill_Secret and Uniform (#1876).

   procedure Give (Bytes : System.Storage_Elements.Storage_Array);
   --  Queue Bytes, after any that are left.

   procedure Refuse;
   --  Fail every read from now on, as an unseeded driver does.

   procedure Read
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);
   --  The next Item'Length bytes, or Success False if too few are queued,
   --  or Refuse was called.

end Test_Random_Feed;
