with Ada.Streams;

with Rose.Capabilities;

with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File;

package Tree_Contract is

   --  The shared checks of Directory, File and Text.Lines (ADR 0074,
   --  implementation step 5; #1932): a tree served as a directory must be
   --  a directory in full, whoever serves it, so the same checks run,
   --  unchanged, against the same tree wherever it is served. The tree is
   --  the one in //library/rose-core-tests/contract.zip
   --  (scripts/make-contract-zip). run_self_tests' contract test checks
   --  it in a directory, a file of the zip kind and a view
   --  (Tests.Contract), and tree_contract on a USB stick in //media (ADR
   --  0078, #2035).

   subtype Directory_Class is
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;

   type Content is (Deep, Readme, Hello, Lines, Noise, Pattern);
   --  What a file of the tree holds: docs/notes/deep.txt,
   --  docs/readme.txt, hello.txt, lines.txt, noise.bin and pattern.bin.

   Noise_Size   : constant := 4_194_304;
   Pattern_Size : constant := 524_288;

   Read_Size : constant := 4096;
   --  The bytes of each read.

   Restart_Interval : constant := 1_048_576;
   --  The zip library keeps a point to restart inflating from every
   --  Restart_Interval bytes of an entry (ADR 0074, section 5).

   function Check
     (Root_Cap : Rose.Capabilities.Capability;
      Name     : String)
      return Boolean;
   --  Check the tree whose Directory interface is Root_Cap: its entries,
   --  in order, their kinds and sizes, and finding them by name; each
   --  directory in it; each file's size, times and bytes, read to the end
   --  and past it; the lines of the two text files; that a name in
   --  another case finds nothing (ADR 0042, section 1); seeks forwards
   --  and backwards, across the zip restart interval, through a large
   --  file of bytes that hardly compress and through one that compresses
   --  well; and that asking for the wrong kind of entry, or an entry or a
   --  line that isn't there, fails. Name says which tree it is when a
   --  check fails, which is put on standard output.

   function Size_Of (Item : Content) return Natural;
   --  The bytes of Item.

   procedure Expected
     (Item   : Content;
      Offset : Natural;
      Into   : out Ada.Streams.Stream_Element_Array);
   --  The bytes of Item from Offset.

   function Matches
     (Item   : Content;
      Offset : Natural;
      Data   : Ada.Streams.Stream_Element_Array)
      return Boolean;
   --  Whether Data is the bytes of Item from Offset.

   function Fail (Message : String) return Boolean;
   --  Put Message, and return False.

   procedure Close (File : in out File_Class);
   procedure Close (Item : in out Directory_Class);
   --  Delete the caps of a client that a call returned.

end Tree_Contract;
