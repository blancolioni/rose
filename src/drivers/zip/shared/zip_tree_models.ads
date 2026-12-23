with Ada.Streams;

with Read_Only_Trees;
with Zip_Trees;

package Zip_Tree_Models is

   --  A zip archive's tree, which Zip_Trees reads, as a model of a
   --  read-only tree (Read_Only_Trees), for Read_Only_Trees.Services to
   --  serve: the tree of the zip kind's command and of the zip viewer
   --  (ADR 0074). Its nodes, sizes and times are Zip_Trees', and so are
   --  the exceptions that its readers raise.

   type Zip_Model is new Read_Only_Trees.Tree with
      record
         Zip : Zip_Trees.Zip_Tree;
         --  Loaded and cleared by the model's holder.
      end record;

   overriding function Root (Model : Zip_Model)
      return Read_Only_Trees.Valid_Node_Id;

   overriding function Is_Directory
     (Model : Zip_Model;
      Node  : Read_Only_Trees.Valid_Node_Id)
      return Boolean;

   overriding function Name
     (Model : Zip_Model;
      Node  : Read_Only_Trees.Valid_Node_Id)
      return String;

   overriding function Path
     (Model : Zip_Model;
      Node  : Read_Only_Trees.Valid_Node_Id)
      return String;

   overriding function Child_Count
     (Model     : Zip_Model;
      Directory : Read_Only_Trees.Valid_Node_Id)
      return Natural;

   overriding function Child
     (Model     : Zip_Model;
      Directory : Read_Only_Trees.Valid_Node_Id;
      Index     : Positive)
      return Read_Only_Trees.Valid_Node_Id;

   overriding function Find
     (Model     : Zip_Model;
      Directory : Read_Only_Trees.Valid_Node_Id;
      Name      : String)
      return Natural;

   overriding function Created
     (Model : Zip_Model;
      Node  : Read_Only_Trees.Valid_Node_Id)
      return Read_Only_Trees.Time;

   overriding function Modified
     (Model : Zip_Model;
      Node  : Read_Only_Trees.Valid_Node_Id)
      return Read_Only_Trees.Time;

   overriding function Size
     (Model : Zip_Model;
      File  : Read_Only_Trees.Valid_Node_Id)
      return Read_Only_Trees.Size_Type;

   overriding function Readable
     (Model : Zip_Model;
      File  : Read_Only_Trees.Valid_Node_Id)
      return Boolean;

   overriding function Unreadable_Reason
     (Model : Zip_Model;
      File  : Read_Only_Trees.Valid_Node_Id)
      return String;

   overriding function New_Reader
     (Model : in out Zip_Model)
      return not null Read_Only_Trees.File_Reader_Access;

   --  A reader of the model's files is a Zip_Trees.File_Reader.

   type Zip_Reader (Model : not null access Zip_Model) is
     new Read_Only_Trees.File_Reader with
      record
         Reader : Zip_Trees.File_Reader;
      end record;

   overriding procedure Open
     (Reader : in out Zip_Reader;
      File   : Read_Only_Trees.Valid_Node_Id);

   overriding function Is_Open (Reader : Zip_Reader) return Boolean;

   overriding function Size
     (Reader : Zip_Reader)
      return Read_Only_Trees.Size_Type;

   overriding function Position
     (Reader : Zip_Reader)
      return Read_Only_Trees.Size_Type;

   overriding procedure Read
     (Reader : in out Zip_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset);

   overriding procedure Seek
     (Reader : in out Zip_Reader;
      To     : Read_Only_Trees.Size_Type);

   overriding procedure Close (Reader : in out Zip_Reader);

end Zip_Tree_Models;
