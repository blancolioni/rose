package body Rose.Launch_Manifests is

   Kind_Letter : constant array (Entry_Kind) of Character :=
     (Cap_Entry => 'c', Word_Entry => 'w', String_Entry => 's',
      List_Entry => 'l');

   ---------
   -- Add --
   ---------

   procedure Add
     (Manifest : in out Writer;
      Kind     : Entry_Kind;
      Name     : String)
   is
      First : constant Positive := Manifest.Length + 1;
      Last  : constant Natural := Manifest.Length + Name'Length + 3;
   begin
      if Last > Max_Text then
         Manifest.Full := True;
         return;
      end if;
      Manifest.Text (First) := Kind_Letter (Kind);
      Manifest.Text (First + 1) := ' ';
      Manifest.Text (First + 2 .. Last - 1) := Name;
      Manifest.Text (Last) := Character'Val (10);
      Manifest.Length := Last;
   end Add;

   -----------
   -- Clear --
   -----------

   procedure Clear (Manifest : in out Writer) is
   begin
      Manifest.Length := 0;
      Manifest.Full := False;
   end Clear;

   --------------
   -- Put_Item --
   --------------

   procedure Put_Item
     (Manifest : Writer;
      Buffer   : in out System.Storage_Elements.Storage_Array;
      Last     : in out System.Storage_Elements.Storage_Offset)
   is
      use System.Storage_Elements;
      Length : constant Storage_Count := Storage_Count (Manifest.Length);
      Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
      Rest   : Storage_Count := Length;
   begin
      if Last + Size > Buffer'Last then
         return;
      end if;

      --  The length, little-endian, then the text, then padding.

      for I in Storage_Offset range 1 .. 4 loop
         Buffer (Last + I) := Storage_Element (Rest mod 256);
         Rest := Rest / 256;
      end loop;
      for I in 1 .. Manifest.Length loop
         Buffer (Last + 4 + Storage_Offset (I)) :=
           Character'Pos (Manifest.Text (I));
      end loop;
      Buffer (Last + 5 + Length .. Last + Size) := (others => 0);
      Last := Last + Size;
   end Put_Item;

end Rose.Launch_Manifests;
