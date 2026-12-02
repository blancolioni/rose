with System.Storage_Elements;

package Rose.Launch_Manifests is

   --  The manifest of a launch call (ADR 0052): the first buffer item of
   --  the call, which names each cap, data word and string that the call
   --  sends, in the order that they are sent. Its text is a line for each,
   --  ended by a line feed:
   --
   --     c NAME   a cap
   --     w NAME   a data word
   --     s NAME   a buffer item
   --     l NAME   a list: a data word, which is the number of its strings,
   --              and that many buffer items
   --
   --  The caps, the data words and the buffer items are each counted in
   --  the order of the lines that name them, so the lines of one kind are
   --  in the order of their kind, and the order between kinds means
   --  nothing.
   --
   --  A cap is named by the full name of its role, such as
   --  Streams.Standard_Output, and an argument by its own name, such as
   --  User. An argument's selector word is named by the argument and
   --  'Selector, such as Input'Selector. Names are compared as Ada
   --  compares identifiers, without regard to case.
   --
   --  The launcher writes the manifest with a Writer, and the command's
   --  main binds it to the names that it declares
   --  (Rose.Launch_Manifests.Bindings). This package is for kernel-target
   --  servers too, which have no secondary stack and propagate no
   --  exceptions, so nothing here raises one. It needs nothing else of
   --  Rose, so that it is tested on the host (make test-launch-manifests).

   Max_Caps : constant := 64;
   --  The most caps a launch call can bring, in all its parts.

   Max_Words : constant := 8;
   --  The most data words a launch call can bring
   --  (Rose.Invocation.Max_Parameter_Words).

   Max_Entries : constant := 96;
   --  The most names a manifest, or a command's declarations, can have.

   Max_Text : constant := 4096;
   --  The longest manifest text, and the most text of a command's
   --  declared names.

   type Entry_Kind is (Cap_Entry, Word_Entry, String_Entry, List_Entry);

   type Writer is private;

   procedure Clear (Manifest : in out Writer);

   procedure Add
     (Manifest : in out Writer;
      Kind     : Entry_Kind;
      Name     : String);
   --  Name the next value of Kind that the call sends. If the manifest is
   --  full, it is left as it is, and it has overflowed.

   function Overflowed (Manifest : Writer) return Boolean;
   --  True if a name was too long for the manifest since it was cleared.

   function Length (Manifest : Writer) return Natural;
   --  The length of the manifest's text.

   function Element
     (Manifest : Writer;
      Index    : Positive)
      return Character;
   --  Character Index of the manifest's text.

   procedure Put_Item
     (Manifest : Writer;
      Buffer   : in out System.Storage_Elements.Storage_Array;
      Last     : in out System.Storage_Elements.Storage_Offset);
   --  Add the manifest to the items in Buffer (Buffer'First .. Last), as a
   --  buffer item: its length, 32 bits little-endian, its text, and
   --  padding to four bytes. If it doesn't fit, nothing is added, and Last
   --  is as it was.

private

   type Writer is
      record
         Text   : String (1 .. Max_Text);
         Length : Natural := 0;
         Full   : Boolean := False;
      end record;

   function Overflowed (Manifest : Writer) return Boolean
   is (Manifest.Full);

   function Length (Manifest : Writer) return Natural
   is (Manifest.Length);

   function Element
     (Manifest : Writer;
      Index    : Positive)
      return Character
   is (Manifest.Text (Index));

end Rose.Launch_Manifests;
