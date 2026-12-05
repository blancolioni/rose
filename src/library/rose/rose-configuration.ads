with Interfaces;

with Rose.Capabilities;
with Rose.Configuration_Text;
with Rose.Interfaces.Streams.Releasable_Reader.Client;

private with Rose.Interfaces.Common.Tree.Client;

package Rose.Configuration is

   --  Settings, read from trees (ADR 0042, #732): an ordinary directory of
   --  one-line files, or any other Common.Tree.
   --
   --  A Settings is a list of trees, its layers, looked up in the order
   --  they were added: overrides first, then defaults (ADR 0042, section
   --  7). Layers are joined leaf by leaf. The first layer that has a path
   --  as a leaf gives its value, so an override of a/b/c hides only
   --  a/b/c, and a/b/d still comes from a later layer. An entry that isn't
   --  a leaf doesn't hide a later layer's leaf.
   --
   --  Paths are names separated by '/' (Rose.Configuration_Text), looked
   --  up one at a time with Find_Entry. A leaf holds one value, as one
   --  line of text, in the spellings of Rose.Configuration_Text.
   --
   --  Defaults belong to the caller. A getter with a default returns it
   --  only when no layer has the path. A leaf that is there but doesn't
   --  hold a value of the kind asked for raises Format_Error, and one that
   --  can't be read raises the error that reading it raised, so that the
   --  caller can say why it used its default.
   --
   --  The library deletes every cap that it gets, of branches, leaves and
   --  readers, once it is done with it. It never deletes the caps of the
   --  trees it is given.
   --
   --  Not yet: Get_Cap, for a configuration server's cap entries, and a
   --  leaf's own typed getters (ADR 0047, section 7), come with #731.

   Not_Found : exception;
   --  No layer has the path as a leaf.

   Format_Error : exception renames Rose.Configuration_Text.Format_Error;

   Max_Layers : constant := 4;

   subtype Colour is Rose.Configuration_Text.Colour;

   function Is_Valid_Path (Path : String) return Boolean
     renames Rose.Configuration_Text.Is_Valid_Path;

   type Settings is limited private;

   function Layer_Count (Item : Settings) return Natural;

   function Open (Tree : Rose.Capabilities.Capability) return Settings;
   --  Settings with one layer, Tree, or with none if Tree is null.

   procedure Add_Layer
     (Item : in out Settings;
      Tree : Rose.Capabilities.Capability)
     with Pre => Layer_Count (Item) < Max_Layers;
   --  Add Tree as the last layer, which is looked up after the others. A
   --  null Tree adds nothing. Tree is the cap of a Common.Tree interface,
   --  such as the Tree_Cap of a directory's client. It stays the
   --  caller's.

   procedure Close (Item : in out Settings);
   --  Delete the caps that Item got to call its layers, and remove them.
   --  The caps of the trees are the caller's, and are kept.

   function Has
     (Item : in out Settings;
      Path : String)
      return Boolean
     with Pre => Is_Valid_Path (Path);
   --  Whether a layer has Path as a leaf.

   function Get_String
     (Item : in out Settings;
      Path : String)
      return String
     with Pre => Is_Valid_Path (Path);
   --  The text of the leaf at Path. Raises Not_Found if no layer has it.

   function Get_String
     (Item    : in out Settings;
      Path    : String;
      Default : String)
      return String
     with Pre => Is_Valid_Path (Path);

   function Get_Boolean
     (Item    : in out Settings;
      Path    : String;
      Default : Boolean)
      return Boolean
     with Pre => Is_Valid_Path (Path);

   function Get_Integer
     (Item    : in out Settings;
      Path    : String;
      Default : Standard.Interfaces.Integer_64)
      return Standard.Interfaces.Integer_64
     with Pre => Is_Valid_Path (Path);

   function Get_Colour
     (Item    : in out Settings;
      Path    : String;
      Default : Colour)
      return Colour
     with Pre => Is_Valid_Path (Path);

   function Get_Choice
     (Item    : in out Settings;
      Path    : String;
      Choices : String;
      Default : Positive)
      return Positive
     with Pre => Is_Valid_Path (Path);
   --  The position, counting from 1, of the leaf's word in Choices, which
   --  are words in lower case separated by single spaces, such as "centre
   --  tile fill".

   procedure Open_Reader
     (Item   : in out Settings;
      Path   : String;
      Reader : out Rose.Interfaces.Streams.Releasable_Reader.Client
                     .Releasable_Reader_Client)
     with Pre => Is_Valid_Path (Path);
   --  Open a reader on the leaf at Path, for a value too large for one
   --  line, such as an image. The reader is the caller's, to close, which
   --  releases it. Raises Not_Found if no layer has the leaf.

   procedure Iterate_Children
     (Item    : in out Settings;
      Path    : String;
      Process : not null access procedure (Name : String))
     with Pre => Path = "" or else Is_Valid_Path (Path);
   --  Call Process with the name of each entry of the branch at Path, or
   --  of the top of the layers if Path is "", in every layer that has it
   --  as a branch, and with each name once. Layers promise nothing about
   --  the order of their entries.

private

   type Layer is limited
      record
         Tree : Rose.Interfaces.Common.Tree.Client.Tree_Client;
         Used : Boolean := False;
      end record;
   --  Used is whether Tree has been called, and so got the caps of its
   --  operations, which Close deletes.

   type Layer_Array is array (1 .. Max_Layers) of Layer;

   type Settings is limited
      record
         Count  : Natural := 0;
         Layers : Layer_Array;
      end record;

   function Layer_Count (Item : Settings) return Natural
   is (Item.Count);

end Rose.Configuration;
