with Ada.Exceptions;

with DCF.Streams;

with Zip_Trees;
with Zip_Tree_Models;

package body Zip_Tree_Sources is

   use Ada.Streams;
   use System.Storage_Elements;

   use type DCF.Streams.Zs_Size_Type;

   --  The bytes, as Zip_Trees reads them, from 1.

   type Byte_Source is new DCF.Streams.Root_Zipstream_Type with
      record
         Next : DCF.Streams.Zs_Index_Type := 1;
      end record;

   overriding procedure Read
     (Stream : in out Byte_Source;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Byte_Source;
      Item   : Stream_Element_Array);
   --  Raises: the archive is read through its bytes.

   overriding procedure Set_Index
     (S  : in out Byte_Source;
      To : DCF.Streams.Zs_Index_Type);

   overriding function Index
     (S : Byte_Source)
      return DCF.Streams.Zs_Index_Type;

   overriding function Size
     (S : Byte_Source)
      return DCF.Streams.Zs_Size_Type;

   overriding function End_Of_Stream (S : Byte_Source) return Boolean;

   --  The service follows the bytes: before each tree operation, it loads
   --  the tree again if their generation has changed.

   type Zip_Service is
     new Read_Only_Trees.Services.Tree_Service with
      record
         Tried            : Boolean := False;
         Tried_Generation : Generation_Number;
         --  Whether the tree has been loaded, or refused, since the server
         --  started, and the generation of the bytes when it was.
      end record;

   overriding procedure Refresh (Service : in out Zip_Service);
   --  Load the tree if the bytes have changed since it was loaded.

   overriding function Is_Current (Service : Zip_Service) return Boolean;
   --  Whether the tree was loaded from the bytes as they are now.

   overriding function Changed_Reason (Service : Zip_Service) return String
   is ("the archive has changed");

   procedure Load_Tree (Service : in out Zip_Service'Class);
   --  Read the tree from the bytes, and set it, or say why not.

   function Refusal (Message : String) return String
   is (if Message = "" then "not a zip archive" else Message);
   --  Why the bytes aren't a tree.

   Source  : aliased Byte_Source;
   Model   : aliased Zip_Tree_Models.Zip_Model;
   Service : aliased Zip_Service (Context);

   -------------------
   -- End_Of_Stream --
   -------------------

   overriding function End_Of_Stream (S : Byte_Source) return Boolean is
   begin
      return S.Next > DCF.Streams.Zs_Size_Type (Length);
   end End_Of_Stream;

   -----------
   -- Index --
   -----------

   overriding function Index
     (S : Byte_Source)
      return DCF.Streams.Zs_Index_Type
   is
   begin
      return S.Next;
   end Index;

   ----------------
   -- Is_Current --
   ----------------

   overriding function Is_Current (Service : Zip_Service) return Boolean is
   begin
      return Service.Tried and then Service.Tried_Generation = Generation
        and then Service.Has_Tree;
   end Is_Current;

   ---------------
   -- Load_Tree --
   ---------------

   --  The service drops the objects of the old tree, and closes their
   --  readers, before the tree they read is cleared.

   procedure Load_Tree (Service : in out Zip_Service'Class) is
   begin
      Service.Invalidate ("the archive is being read");

      Model.Zip.Clear;
      Service.Tried := True;
      Service.Tried_Generation := Generation;

      Source.Next := 1;
      Model.Zip.Load (Source'Access);
      Service.Set_Tree (Model'Access);
   exception
      when E : Zip_Trees.Not_A_Tree =>
         Service.Invalidate (Refusal (Ada.Exceptions.Exception_Message (E)));
      when others =>
         Service.Invalidate ("not a zip archive");
   end Load_Tree;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Byte_Source;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Next : constant DCF.Streams.Zs_Size_Type := Stream.Next;
   begin
      if Item'Length = 0
        or else Next > DCF.Streams.Zs_Size_Type (Length)
      then
         Last := Item'First - 1;
         return;
      end if;

      Read_Bytes (Storage_Count (Next - 1), Item, Last);
      Stream.Next := Next + DCF.Streams.Zs_Size_Type (Last - Item'First + 1);
   end Read;

   -------------
   -- Refresh --
   -------------

   overriding procedure Refresh (Service : in out Zip_Service) is
   begin
      if not Service.Tried or else Service.Tried_Generation /= Generation
      then
         Load_Tree (Service);
      end if;
   end Refresh;

   ---------------
   -- Set_Index --
   ---------------

   overriding procedure Set_Index
     (S  : in out Byte_Source;
      To : DCF.Streams.Zs_Index_Type)
   is
   begin
      S.Next := To;
   end Set_Index;

   ----------
   -- Size --
   ----------

   overriding function Size
     (S : Byte_Source)
      return DCF.Streams.Zs_Size_Type
   is
      pragma Unreferenced (S);
   begin
      return DCF.Streams.Zs_Size_Type (Length);
   end Size;

   ----------
   -- Tree --
   ----------

   function Tree return not null Read_Only_Trees.Services.Service_Access is
   begin
      return Service'Access;
   end Tree;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Stream : in out Byte_Source;
      Item   : Stream_Element_Array)
   is
      pragma Unreferenced (Stream, Item);
   begin
      raise Constraint_Error with "the archive is read through its bytes";
   end Write;

end Zip_Tree_Sources;
