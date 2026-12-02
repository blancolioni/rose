package Rose.Launch_Manifests.Bindings is

   --  The command's side of a launch call's manifest (ADR 0052): the names
   --  that a command declares, and binding a manifest to them. The main
   --  that the IDL compiler generates declares them, and
   --  Rose.Command_Line.Launch.Receive binds the call. Not for
   --  kernel-target servers, since names are returned as strings.

   function Text (Manifest : Writer) return String;
   --  The manifest's text.

   ------------------
   -- Declarations --
   ------------------

   type Declarations is private;
   --  The names that a command declares, numbered from 1 in the order in
   --  which they are added.

   procedure Clear (Declared : in out Declarations);

   procedure Add
     (Declared : in out Declarations;
      Kind     : Entry_Kind;
      Name     : String;
      Required : Boolean := False);
   --  Declare Name, the next of Declared. A Required argument has no
   --  default, and a launch that doesn't send it fails. Raises
   --  Constraint_Error if Declared is full.

   function Count (Declared : Declarations) return Natural;

   function Kind
     (Declared : Declarations;
      Index    : Positive)
      return Entry_Kind;

   function Name
     (Declared : Declarations;
      Index    : Positive)
      return String;

   -------------
   -- Binding --
   -------------

   type Sent_Place is
      record
         Sent  : Boolean := False;
         Index : Natural := 0;
         --  The index of the cap, from 0, the data word, from 0, or the
         --  buffer item, from 1 (the manifest is item 1); for a list, its
         --  first item.
         Word  : Natural := 0;
         --  For a list, the data word that holds its number of strings.
         Count : Natural := 0;
         --  For a list, its number of strings.
      end record;
   --  Where a declared name is in the call, if the call sent it.

   type Sent_Places is array (1 .. Max_Entries) of Sent_Place;
   --  By the number of the declaration.

   type Cap_Flags is array (0 .. Max_Caps - 1) of Boolean;

   type Word_Values is array (0 .. Max_Words - 1) of Natural;

   type Bind_Status is
     (Bound, Bad_Manifest, Repeated_Name, Wrong_Kind, Missing_Argument);

   type Bad_Reason is
     (Not_A_Line, Too_Many_Lines, Too_Few_Caps, Too_Few_Words,
      Too_Few_Items);
   --  Why a manifest is bad: a line isn't "<kind> <name>", there are more
   --  lines than Max_Entries, or a line names a cap, a word or an item
   --  that the call didn't send.

   type Binding is
      record
         Status       : Bind_Status := Bound;
         Places       : Sent_Places;
         Unknown_Caps : Cap_Flags := (others => False);
         --  The caps that the call sent under names that aren't declared:
         --  the command deletes them.
         Problem      : Natural := 0;
         --  For Bad_Manifest and Repeated_Name, the manifest line, and for
         --  Wrong_Kind and Missing_Argument, the declaration, that the
         --  status is about.
         Reason       : Bad_Reason := Not_A_Line;
         --  For Bad_Manifest.
      end record;

   procedure Bind
     (Declared   : Declarations;
      Manifest   : String;
      Cap_Count  : Natural;
      Words      : Word_Values;
      Word_Count : Natural;
      Item_Count : Natural;
      Result     : out Binding);
   --  Bind the Manifest of a call that sent Cap_Count caps, Word_Count
   --  data words with the values Words, and Item_Count buffer items, the
   --  manifest among them, to the names Declared:
   --
   --    Bad_Manifest       the manifest is not one, or names more caps,
   --                       words or items than the call sent
   --    Repeated_Name      the manifest names something twice
   --    Wrong_Kind         a declared name is sent as another kind
   --    Missing_Argument   a Required name isn't sent
   --
   --  A declared name that isn't sent, and isn't required, is not Sent.
   --  An unknown name is ignored, and if it is a cap, it is in
   --  Unknown_Caps.

   function Message
     (Declared : Declarations;
      Manifest : String;
      Result   : Binding)
      return String;
   --  What is wrong with the launch, for the command's failure: such as
   --  "missing argument User". "" if it is Bound.

   function Same_Name (Left, Right : String) return Boolean;
   --  True if Left and Right are the same name, without regard to case.

private

   type Name_Slice is
      record
         First : Positive := 1;
         Last  : Natural := 0;
      end record;

   type Declared_Entry is
      record
         Kind     : Entry_Kind := Cap_Entry;
         Name     : Name_Slice;
         Required : Boolean := False;
      end record;

   type Declared_Entries is array (1 .. Max_Entries) of Declared_Entry;

   type Declarations is
      record
         Text    : String (1 .. Max_Text);
         Length  : Natural := 0;
         Entries : Declared_Entries;
         Count   : Natural := 0;
      end record;

end Rose.Launch_Manifests.Bindings;
