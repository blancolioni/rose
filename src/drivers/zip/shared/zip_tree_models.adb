package body Zip_Tree_Models is

   use Read_Only_Trees;

   function Zip_Node (Node : Valid_Node_Id) return Zip_Trees.Valid_Node_Id
   is (Zip_Trees.Valid_Node_Id (Node));

   -----------
   -- Child --
   -----------

   overriding function Child
     (Model     : Zip_Model;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
   is (Valid_Node_Id (Model.Zip.Child (Zip_Node (Directory), Index)));

   -----------------
   -- Child_Count --
   -----------------

   overriding function Child_Count
     (Model     : Zip_Model;
      Directory : Valid_Node_Id)
      return Natural
   is (Model.Zip.Child_Count (Zip_Node (Directory)));

   -----------
   -- Close --
   -----------

   overriding procedure Close (Reader : in out Zip_Reader) is
   begin
      Zip_Trees.Close (Reader.Reader);
   end Close;

   -------------
   -- Created --
   -------------

   overriding function Created
     (Model : Zip_Model;
      Node  : Valid_Node_Id)
      return Read_Only_Trees.Time
   is (Read_Only_Trees.Time (Model.Zip.Created (Zip_Node (Node))));

   ----------
   -- Find --
   ----------

   overriding function Find
     (Model     : Zip_Model;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
   is (Model.Zip.Child_Index (Zip_Node (Directory), Name));

   ------------------
   -- Is_Directory --
   ------------------

   overriding function Is_Directory
     (Model : Zip_Model;
      Node  : Valid_Node_Id)
      return Boolean
   is (Model.Zip.Is_Directory (Zip_Node (Node)));

   -------------
   -- Is_Open --
   -------------

   overriding function Is_Open (Reader : Zip_Reader) return Boolean
   is (Zip_Trees.Is_Open (Reader.Reader));

   --------------
   -- Modified --
   --------------

   overriding function Modified
     (Model : Zip_Model;
      Node  : Valid_Node_Id)
      return Read_Only_Trees.Time
   is (Read_Only_Trees.Time (Model.Zip.Modified (Zip_Node (Node))));

   ----------
   -- Name --
   ----------

   overriding function Name
     (Model : Zip_Model;
      Node  : Valid_Node_Id)
      return String
   is (Model.Zip.Name (Zip_Node (Node)));

   ----------------
   -- New_Reader --
   ----------------

   overriding function New_Reader
     (Model : in out Zip_Model)
      return not null File_Reader_Access
   is (new Zip_Reader (Model'Unchecked_Access));

   ----------
   -- Open --
   ----------

   overriding procedure Open
     (Reader : in out Zip_Reader;
      File   : Valid_Node_Id)
   is
   begin
      Zip_Trees.Open (Reader.Reader, Reader.Model.Zip, Zip_Node (File));
   end Open;

   ----------
   -- Path --
   ----------

   overriding function Path
     (Model : Zip_Model;
      Node  : Valid_Node_Id)
      return String
   is (Model.Zip.Path (Zip_Node (Node)));

   --------------
   -- Position --
   --------------

   overriding function Position
     (Reader : Zip_Reader)
      return Size_Type
   is (Size_Type (Zip_Trees.Position (Reader.Reader)));

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Reader : in out Zip_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
   is
   begin
      Zip_Trees.Read (Reader.Reader, Buffer, Last);
   end Read;

   --------------
   -- Readable --
   --------------

   overriding function Readable
     (Model : Zip_Model;
      File  : Valid_Node_Id)
      return Boolean
   is (Model.Zip.Readable (Zip_Node (File)));

   ----------
   -- Root --
   ----------

   overriding function Root (Model : Zip_Model) return Valid_Node_Id is
      pragma Unreferenced (Model);
   begin
      return Valid_Node_Id (Zip_Trees.Root);
   end Root;

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Reader : in out Zip_Reader;
      To     : Size_Type)
   is
   begin
      Zip_Trees.Seek (Reader.Reader, Zip_Trees.Size_Type (To));
   end Seek;

   ----------
   -- Size --
   ----------

   overriding function Size
     (Model : Zip_Model;
      File  : Valid_Node_Id)
      return Size_Type
   is (Size_Type (Model.Zip.Size (Zip_Node (File))));

   ----------
   -- Size --
   ----------

   overriding function Size
     (Reader : Zip_Reader)
      return Size_Type
   is (Size_Type (Zip_Trees.Size (Reader.Reader)));

   -----------------------
   -- Unreadable_Reason --
   -----------------------

   overriding function Unreadable_Reason
     (Model : Zip_Model;
      File  : Valid_Node_Id)
      return String
   is (Model.Zip.Unreadable_Reason (Zip_Node (File)));

end Zip_Tree_Models;
