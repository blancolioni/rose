with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Hash;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.System_Calls;

package body Rose.Configuration is

   package Tree renames Rose.Interfaces.Common.Tree;
   package Readable renames Rose.Interfaces.Streams.Readable;
   package Releasable_Reader renames
     Rose.Interfaces.Streams.Releasable_Reader;

   use type Tree.Entry_Kind;

   package Name_Sets is
     new Ada.Containers.Indefinite_Hashed_Sets
       (Element_Type        => String,
        Hash                => Ada.Strings.Hash,
        Equivalent_Elements => "=");

   procedure Close_Tree (Item : in out Tree.Tree_Object'Class);
   --  Delete the caps of a branch that a tree gave.

   procedure Find_Leaf
     (Item    : in out Settings;
      Path    : String;
      Process : not null access procedure
                  (Leaf : in out Readable.Readable_Object'Class);
      Found   : out Boolean);
   --  Call Process with the leaf at Path, in the first layer that has it.
   --  Found is whether a layer did.

   procedure Read_Leaf
     (Leaf   : in out Readable.Readable_Object'Class;
      Text   : out String;
      Length : out Natural)
     with Pre => Text'First = 1
       and then Text'Length >= Rose.Configuration_Text.Max_Leaf_Length;
   --  Read the whole of Leaf, and put the value it holds in Text (1 ..
   --  Length): its contents without their line ending.

   function Text_Of
     (Item  : in out Settings;
      Path  : String;
      Found : out Boolean)
      return String;
   --  The value of the leaf at Path, if a layer has it, or "".

   procedure With_Branch
     (Item    : in out Tree.Tree_Object'Class;
      Path    : String;
      Next    : Positive;
      Depth   : Natural;
      Process : not null access procedure
                  (Branch : in out Tree.Tree_Object'Class);
      Found   : out Boolean);
   --  Follow Depth names of Path from Item, starting with the name at
   --  Next, and call Process with the branch they lead to. Found is
   --  whether each was a branch. Every branch on the way is closed.

   ---------------
   -- Add_Layer --
   ---------------

   procedure Add_Layer
     (Item : in out Settings;
      Tree : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Tree /= Rose.Capabilities.Null_Capability then
         Item.Count := Item.Count + 1;
         Rose.Interfaces.Common.Tree.Client.Open
           (Item.Layers (Item.Count).Tree, Tree);
         Item.Layers (Item.Count).Used := False;
      end if;
   end Add_Layer;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Settings) is
      package Client renames Rose.Interfaces.Common.Tree.Client;
   begin
      for Layer of Item.Layers (1 .. Item.Count) loop
         if Layer.Used then
            Rose.System_Calls.Delete_Cap
              (Client.Get_Entry_Count_Cap (Layer.Tree));
            Rose.System_Calls.Delete_Cap
              (Client.Get_Entry_Name_Cap (Layer.Tree));
            Rose.System_Calls.Delete_Cap
              (Client.Get_Entry_Kind_Of_Cap (Layer.Tree));
            Rose.System_Calls.Delete_Cap
              (Client.Get_Find_Entry_Cap (Layer.Tree));
            Rose.System_Calls.Delete_Cap
              (Client.Get_Get_Branch_Cap (Layer.Tree));
            Rose.System_Calls.Delete_Cap
              (Client.Get_Get_Leaf_Cap (Layer.Tree));
         end if;
         Client.Open (Layer.Tree, Rose.Capabilities.Null_Capability);
         Layer.Used := False;
      end loop;
      Item.Count := 0;
   end Close;

   ----------------
   -- Close_Tree --
   ----------------

   procedure Close_Tree (Item : in out Tree.Tree_Object'Class) is
   begin
      Rose.Interfaces.Common.Tree.Client.Close
        (Rose.Interfaces.Common.Tree.Client.Tree_Client (Item));
   end Close_Tree;

   ---------------
   -- Find_Leaf --
   ---------------

   procedure Find_Leaf
     (Item    : in out Settings;
      Path    : String;
      Process : not null access procedure
                  (Leaf : in out Readable.Readable_Object'Class);
      Found   : out Boolean)
   is
      Count     : constant Positive :=
        Rose.Configuration_Text.Segment_Count (Path);
      Leaf_Name : constant String :=
        Rose.Configuration_Text.Segment (Path, Count);
      Has_Leaf  : Boolean := False;

      procedure In_Branch (Branch : in out Tree.Tree_Object'Class);

      ---------------
      -- In_Branch --
      ---------------

      procedure In_Branch (Branch : in out Tree.Tree_Object'Class) is
         Index : constant Natural := Branch.Find_Entry (Leaf_Name);
      begin
         if Index /= 0 and then Branch.Entry_Kind_Of (Index) = Tree.Leaf then
            declare
               Leaf : Readable.Readable_Object'Class :=
                 Branch.Get_Leaf (Index);
            begin
               Has_Leaf := True;
               Process (Leaf);
               Readable.Client.Close (Readable.Client.Readable_Client (Leaf));
            exception
               when others =>
                  Readable.Client.Close
                    (Readable.Client.Readable_Client (Leaf));
                  raise;
            end;
         end if;
      end In_Branch;

   begin
      Found := False;
      for Layer of Item.Layers (1 .. Item.Count) loop
         declare
            Has_Branch : Boolean;
         begin
            Layer.Used := True;
            With_Branch
              (Item    => Layer.Tree,
               Path    => Path,
               Next    => 1,
               Depth   => Count - 1,
               Process => In_Branch'Access,
               Found   => Has_Branch);
            if Has_Leaf then
               Found := True;
               return;
            end if;
         end;
      end loop;
   end Find_Leaf;

   ----------------
   -- Get_Boolean --
   ----------------

   function Get_Boolean
     (Item    : in out Settings;
      Path    : String;
      Default : Boolean)
      return Boolean
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      return (if Found
              then Rose.Configuration_Text.Boolean_Value (Text)
              else Default);
   exception
      when E : Format_Error =>
         raise Format_Error with
           Path & ": " & Ada.Exceptions.Exception_Message (E);
   end Get_Boolean;

   ---------------
   -- Get_Choice --
   ---------------

   function Get_Choice
     (Item    : in out Settings;
      Path    : String;
      Choices : String;
      Default : Positive)
      return Positive
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      return (if Found
              then Rose.Configuration_Text.Choice_Value (Text, Choices)
              else Default);
   exception
      when E : Format_Error =>
         raise Format_Error with
           Path & ": " & Ada.Exceptions.Exception_Message (E);
   end Get_Choice;

   ----------------
   -- Get_Colour --
   ----------------

   function Get_Colour
     (Item    : in out Settings;
      Path    : String;
      Default : Colour)
      return Colour
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      return (if Found
              then Rose.Configuration_Text.Colour_Value (Text)
              else Default);
   exception
      when E : Format_Error =>
         raise Format_Error with
           Path & ": " & Ada.Exceptions.Exception_Message (E);
   end Get_Colour;

   -----------------
   -- Get_Integer --
   -----------------

   function Get_Integer
     (Item    : in out Settings;
      Path    : String;
      Default : Standard.Interfaces.Integer_64)
      return Standard.Interfaces.Integer_64
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      return (if Found
              then Rose.Configuration_Text.Integer_Value (Text)
              else Default);
   exception
      when E : Format_Error =>
         raise Format_Error with
           Path & ": " & Ada.Exceptions.Exception_Message (E);
   end Get_Integer;

   ----------------
   -- Get_String --
   ----------------

   function Get_String
     (Item : in out Settings;
      Path : String)
      return String
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      if not Found then
         raise Not_Found with Path;
      end if;
      return Text;
   end Get_String;

   ----------------
   -- Get_String --
   ----------------

   function Get_String
     (Item    : in out Settings;
      Path    : String;
      Default : String)
      return String
   is
      Found : Boolean;
      Text  : constant String := Text_Of (Item, Path, Found);
   begin
      return (if Found then Text else Default);
   end Get_String;

   ---------
   -- Has --
   ---------

   function Has
     (Item : in out Settings;
      Path : String)
      return Boolean
   is
      procedure Ignore (Leaf : in out Readable.Readable_Object'Class)
      is null;

      Found : Boolean;
   begin
      Find_Leaf (Item, Path, Ignore'Access, Found);
      return Found;
   end Has;

   ----------------------
   -- Iterate_Children --
   ----------------------

   procedure Iterate_Children
     (Item    : in out Settings;
      Path    : String;
      Process : not null access procedure (Name : String))
   is
      Seen  : Name_Sets.Set;
      Depth : constant Natural :=
        (if Path = ""
         then 0
         else Rose.Configuration_Text.Segment_Count (Path));

      procedure List (Branch : in out Tree.Tree_Object'Class);

      ----------
      -- List --
      ----------

      procedure List (Branch : in out Tree.Tree_Object'Class) is
      begin
         for Index in 1 .. Branch.Entry_Count loop
            declare
               Name : constant String := Branch.Entry_Name (Index);
            begin
               if not Seen.Contains (Name) then
                  Seen.Insert (Name);
                  Process (Name);
               end if;
            end;
         end loop;
      end List;

   begin
      for Layer of Item.Layers (1 .. Item.Count) loop
         declare
            Has_Branch : Boolean;
         begin
            Layer.Used := True;
            With_Branch
              (Item    => Layer.Tree,
               Path    => Path,
               Next    => 1,
               Depth   => Depth,
               Process => List'Access,
               Found   => Has_Branch);
         end;
      end loop;
   end Iterate_Children;

   ----------
   -- Open --
   ----------

   function Open (Tree : Rose.Capabilities.Capability) return Settings is
   begin
      return Result : Settings do
         Add_Layer (Result, Tree);
      end return;
   end Open;

   -----------------
   -- Open_Reader --
   -----------------

   procedure Open_Reader
     (Item   : in out Settings;
      Path   : String;
      Reader : out Rose.Interfaces.Streams.Releasable_Reader.Client
                     .Releasable_Reader_Client)
   is
      package Reader_Client renames
        Rose.Interfaces.Streams.Releasable_Reader.Client;

      procedure Open_On (Leaf : in out Readable.Readable_Object'Class);

      -------------
      -- Open_On --
      -------------

      procedure Open_On (Leaf : in out Readable.Readable_Object'Class) is
         Opened : Releasable_Reader.Releasable_Reader_Object'Class :=
           Leaf.Open_Reader;
      begin
         --  Opened holds only the reader's cap, which goes to Reader.
         Reader_Client.Open
           (Reader,
            Reader_Client.Get_Interface_Cap
              (Reader_Client.Releasable_Reader_Client (Opened)));
      end Open_On;

      Found : Boolean;
   begin
      Find_Leaf (Item, Path, Open_On'Access, Found);
      if not Found then
         raise Not_Found with Path;
      end if;
   end Open_Reader;

   ---------------
   -- Read_Leaf --
   ---------------

   procedure Read_Leaf
     (Leaf   : in out Readable.Readable_Object'Class;
      Text   : out String;
      Length : out Natural)
   is
      use Ada.Streams;

      Reader : Releasable_Reader.Releasable_Reader_Object'Class :=
        Leaf.Open_Reader;
      Buffer : Stream_Element_Array
        (1 .. Rose.Configuration_Text.Max_Leaf_Length + 3);
      --  Room for the longest value, a carriage return and a line feed,
      --  and one more byte, which shows that the leaf is too long.
      Count  : Stream_Element_Offset := 0;
      Last   : Stream_Element_Offset;
   begin
      --  A generated Read gives in Last the number of elements it read,
      --  as if its buffer started at 1, so each read goes into one that
      --  does (idle#93).

      while Count < Buffer'Last loop
         declare
            Chunk : Stream_Element_Array (1 .. Buffer'Last - Count);
         begin
            Reader.Read (Chunk, Last);
            exit when Last < 1;
            Buffer (Count + 1 .. Count + Last) := Chunk (1 .. Last);
            Count := Count + Last;
         end;
      end loop;

      Rose.Interfaces.Streams.Releasable_Reader.Client.Close
        (Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client (Reader));

      if Count = Buffer'Last then
         raise Format_Error with "a leaf longer than one line can hold";
      end if;

      declare
         Raw : String (1 .. Natural (Count));
      begin
         for I in Raw'Range loop
            Raw (I) := Character'Val (Buffer (Stream_Element_Offset (I)));
         end loop;

         declare
            Value : constant String := Rose.Configuration_Text.Leaf_Text (Raw);
         begin
            Length := Value'Length;
            Text (1 .. Length) := Value;
         end;
      end;
   end Read_Leaf;

   -------------
   -- Text_Of --
   -------------

   function Text_Of
     (Item  : in out Settings;
      Path  : String;
      Found : out Boolean)
      return String
   is
      Text   : String (1 .. Rose.Configuration_Text.Max_Leaf_Length);
      Length : Natural := 0;

      procedure Read (Leaf : in out Readable.Readable_Object'Class);

      ----------
      -- Read --
      ----------

      procedure Read (Leaf : in out Readable.Readable_Object'Class) is
      begin
         Read_Leaf (Leaf, Text, Length);
      end Read;

   begin
      Find_Leaf (Item, Path, Read'Access, Found);
      return Text (1 .. Length);
   exception
      when E : Format_Error =>
         raise Format_Error with
           Path & ": " & Ada.Exceptions.Exception_Message (E);
   end Text_Of;

   -----------------
   -- With_Branch --
   -----------------

   procedure With_Branch
     (Item    : in out Tree.Tree_Object'Class;
      Path    : String;
      Next    : Positive;
      Depth   : Natural;
      Process : not null access procedure
                  (Branch : in out Tree.Tree_Object'Class);
      Found   : out Boolean)
   is
   begin
      if Depth = 0 then
         Process (Item);
         Found := True;
         return;
      end if;

      declare
         Index : constant Natural :=
           Item.Find_Entry (Rose.Configuration_Text.Segment (Path, Next));
      begin
         if Index = 0 or else Item.Entry_Kind_Of (Index) /= Tree.Branch then
            Found := False;
            return;
         end if;

         declare
            Branch : Tree.Tree_Object'Class := Item.Get_Branch (Index);
         begin
            With_Branch (Branch, Path, Next + 1, Depth - 1, Process, Found);
            Close_Tree (Branch);
         exception
            when others =>
               Close_Tree (Branch);
               raise;
         end;
      end;
   end With_Branch;

end Rose.Configuration;
