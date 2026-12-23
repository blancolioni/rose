with Ada.Streams;
with System.Storage_Elements;

with Rose.Server;

with Read_Only_Trees.Services;

generic
   Context : not null access Rose.Server.Server_Context;
   --  The context that serves the tree's objects.

   type Generation_Number is private;
   with function Generation return Generation_Number;
   --  A value that changes whenever the bytes do. It is asked for before
   --  each tree operation.

   with function Length return System.Storage_Elements.Storage_Count;
   --  How many bytes there are.

   with procedure Read_Bytes
     (Offset : System.Storage_Elements.Storage_Count;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  The bytes from Offset, counting from 0: as many as Item holds, or
   --  fewer only if the bytes end first.

package Zip_Tree_Sources is

   --  The tree that a zip archive's bytes hold (ADR 0074, sections 3 to
   --  7), served read-only by a Read_Only_Trees.Services.Tree_Service:
   --  shared by the zip kind's command, whose bytes are its file's, and
   --  the zip viewer, whose bytes are another file's (section 9). The
   --  tree is read with Zip_Trees (Zip_Tree_Models) the first time a tree
   --  operation is asked for after the bytes change, which sets the tree
   --  again, so the objects given out before then fail, with "the archive
   --  has changed". If the bytes aren't a zip archive, every operation on
   --  the root and on the tree's objects fails, with the reason. The root
   --  is the archive itself, which its command serves, and which follows
   --  its bytes.

   subtype Time is Read_Only_Trees.Services.Time;

   subtype Tree_Class is Read_Only_Trees.Services.Tree_Class;
   subtype Readable_Class is Read_Only_Trees.Services.Readable_Class;
   subtype File_Class is Read_Only_Trees.Services.File_Class;
   subtype Directory_Class is Read_Only_Trees.Services.Directory_Class;
   subtype Special_Reader_Class is
     Read_Only_Trees.Services.Special_Reader_Class;

   function Tree return not null Read_Only_Trees.Services.Service_Access;
   --  The service of the archive's tree.

end Zip_Tree_Sources;
