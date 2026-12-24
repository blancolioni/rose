with System.Storage_Elements;

with Rose.Command_Line.Items;
with Rose.Interfaces.Objects;
with Rose.System_Calls;
with Rose.Threads;

package body Rose.Command_Line.Launch_Client is

   use System.Storage_Elements;
   use type Rose.Words.Word;

   Max_Buffer_Length : constant := 4096;
   --  As Rose.Command_Line.Launch.Max_Buffer_Length.

   Page_Size : constant := 4096;

   type Call_Slot is
      record
         Buffer     : Storage_Array (1 .. Max_Buffer_Length);
         --  The buffer of the launch call, which the kernel shares with
         --  the command page by page. It is lent writable, so that the
         --  command can write its string results, or its failure message,
         --  into it (#431).

         Items      : Storage_Array (1 .. Max_Buffer_Length);
         Items_Last : Storage_Count := 0;
         --  The string items added since the last Start, which Invoke
         --  puts in the buffer after the manifest.

         Manifest   : Rose.Launch_Manifests.Writer;
         --  The names of what has been added since the last Start.

         In_Use     : Boolean := False;
         Next       : Slot_Access := null;
      end record
     with Alignment => Page_Size;
   --  The buffer comes first, so that it is page-aligned.

   First_Slot : aliased Call_Slot;
   --  The pool's first slot, so that a program that makes one call at a
   --  time never allocates one.

   Slots : constant Slot_Access := First_Slot'Access;
   --  The pool, linked by Next, in which slots are never freed.

   function Claim_Slot return Slot_Access;
   --  A slot that no call is using, from the pool, or a new one.

   procedure Release_Slot (Slot : Slot_Access);
   --  Give Slot back to the pool.

   Max_Result_Caps : constant := 4;
   --  As Rose.Command_Line.Launch.Max_Result_Caps.

   procedure Add_Item
     (Target : in out Storage_Array;
      Last   : in out Storage_Count;
      Value  : String);
   --  Add Value to the items in Target (1 .. Last). Raises
   --  Constraint_Error if it doesn't fit.

   procedure Add_Cap
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability);

   procedure Add_Word
     (Call  : in out Launch_Call;
      Kind  : Rose.Launch_Manifests.Entry_Kind;
      Name  : String;
      Value : Rose.Words.Word);

   -------------
   -- Add_Cap --
   -------------

   procedure Add_Cap
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability)
   is
   begin
      if Call.Cap_Count = Max_Caps then
         raise Constraint_Error with "too many caps in a launch call";
      end if;
      Rose.Launch_Manifests.Add
        (Call.Slot.Manifest, Rose.Launch_Manifests.Cap_Entry, Name);
      Call.Caps (Call.Cap_Count) := Cap;
      Call.Cap_Count := Call.Cap_Count + 1;
   end Add_Cap;

   --------------
   -- Add_Item --
   --------------

   procedure Add_Item
     (Target : in out Storage_Array;
      Last   : in out Storage_Count;
      Value  : String)
   is
      Length : constant Storage_Count := Value'Length;
      Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
      Rest   : Storage_Count := Length;
   begin
      if Last + Size > Target'Last then
         raise Constraint_Error with "launch arguments too long";
      end if;

      --  The length, little-endian, then the text, then padding.

      for I in Storage_Offset range 1 .. 4 loop
         Target (Last + I) := Storage_Element (Rest mod 256);
         Rest := Rest / 256;
      end loop;
      for I in Value'Range loop
         Target (Last + 5 + Storage_Offset (I - Value'First)) :=
           Character'Pos (Value (I));
      end loop;
      Target (Last + 5 + Length .. Last + Size) := (others => 0);
      Last := Last + Size;
   end Add_Item;

   --------------
   -- Add_Word --
   --------------

   procedure Add_Word
     (Call  : in out Launch_Call;
      Kind  : Rose.Launch_Manifests.Entry_Kind;
      Name  : String;
      Value : Rose.Words.Word)
   is
   begin
      if Call.Word_Count > Call.Words'Last then
         raise Constraint_Error with "too many words in a launch call";
      end if;
      Rose.Launch_Manifests.Add (Call.Slot.Manifest, Kind, Name);
      Call.Words (Call.Word_Count) := Value;
      Call.Word_Count := Call.Word_Count + 1;
   end Add_Word;

   ----------------------
   -- Boolean_Argument --
   ----------------------

   procedure Boolean_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : Boolean)
   is
   begin
      Add_Word
        (Call, Rose.Launch_Manifests.Word_Entry, Name,
         (if Value then 1 else 0));
   end Boolean_Argument;

   --------------------
   -- Boolean_Result --
   --------------------

   function Boolean_Result
     (Call : Launch_Call;
      Word : Positive)
      return Boolean
   is (Natural_Result (Call, Word) /= 0);

   ------------------
   -- Cap_Argument --
   ------------------

   procedure Cap_Argument
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability)
   is
   begin
      Add_Cap (Call, Name, Cap);
   end Cap_Argument;

   ----------------
   -- Cap_Result --
   ----------------

   function Cap_Result
     (Call  : Launch_Call;
      Index : Natural)
      return Rose.Capabilities.Capability
   is
   begin
      if Index >= Rose.Invocation.Sent_Cap_Count (Call.Params) then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Call.Params.Caps (Rose.Invocation.Capability_Index (Index));
   end Cap_Result;

   ----------------
   -- Claim_Slot --
   ----------------

   function Claim_Slot return Slot_Access is
      Slot : Slot_Access := Slots;
   begin
      Rose.Threads.Hold_Switching;
      while Slot /= null and then Slot.In_Use loop
         Slot := Slot.Next;
      end loop;
      if Slot /= null then
         Slot.In_Use := True;
         Rose.Threads.Release_Switching;
         return Slot;
      end if;
      Rose.Threads.Release_Switching;

      --  Every slot is in use: allocate one, without the hold, since
      --  growing the heap may make calls.

      Slot := new Call_Slot;
      if To_Integer (Slot.Buffer'Address) mod Page_Size /= 0 then
         raise Program_Error with "launch buffer not page-aligned";
      end if;
      Slot.In_Use := True;

      Rose.Threads.Hold_Switching;
      Slot.Next := First_Slot.Next;
      First_Slot.Next := Slot;
      Rose.Threads.Release_Switching;
      return Slot;
   end Claim_Slot;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Call : in out Launch_Call) is
   begin
      if Call.Slot /= null then
         Release_Slot (Call.Slot);
         Call.Slot := null;
      end if;
   end Finalize;

   ------------
   -- Invoke --
   ------------

   procedure Invoke (Call : in out Launch_Call) is
      Completed : constant Rose.Words.Word := 0;
      Slot      : Call_Slot renames Call.Slot.all;
      Buffer    : Storage_Array renames Slot.Buffer;
      Last      : Storage_Count := 0;
   begin
      Rose.Launch_Manifests.Put_Item (Slot.Manifest, Buffer, Last);
      if Rose.Launch_Manifests.Overflowed (Slot.Manifest)
        or else Last = 0
        or else Last + Slot.Items_Last > Buffer'Last
      then
         raise Constraint_Error with "launch arguments too long";
      end if;
      Buffer (Last + 1 .. Last + Slot.Items_Last) :=
        Slot.Items (1 .. Slot.Items_Last);

      Rose.System_Calls.Initialize_Send (Call.Params, Call.Endpoint);
      for Value of Call.Words (0 .. Call.Word_Count - 1) loop
         Rose.System_Calls.Send_Word (Call.Params, Value);
      end loop;
      declare
         Caps : Rose.Capabilities.Capability_Array (1 .. Call.Cap_Count);
      begin
         for I in Caps'Range loop
            Caps (I) := Call.Caps (I - 1);
         end loop;
         Rose.System_Calls.Send_Caps (Call.Params, Caps);
      end;
      Rose.System_Calls.Send_Buffer
        (Call.Params, Buffer'Length, Buffer'Address, True);
      Rose.System_Calls.Receive_Words
        (Call.Params, Rose.Invocation.Max_Parameter_Words);
      Rose.System_Calls.Receive_Caps (Call.Params, Max_Result_Caps);
      Rose.System_Calls.Invoke_Capability (Call.Params);

      if Call.Params.Control.Flags (Rose.Invocation.Error) then
         declare
            use type Rose.Invocation.Invocation_Error;
         begin
            if Call.Params.Control.Error = Rose.Invocation.Interrupted then
               raise Rose.Interfaces.Objects.Interrupted
                 with "launch call interrupted";
            end if;
         end;
         raise Rose.Interfaces.Objects.Invocation_Error
           with "launch call failed";
      end if;

      if Rose.Invocation.Sent_Word_Count (Call.Params) = 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "not a launch reply";
      end if;

      if Call.Params.Data (0) /= Completed then
         if Rose.Invocation.Sent_Word_Count (Call.Params) > 1 then
            declare
               Length  : constant Storage_Count :=
                 Storage_Count'Min
                   (Storage_Count (Call.Params.Data (1)), Buffer'Length);
               Message : String (1 .. Natural (Length));
            begin
               for I in Message'Range loop
                  Message (I) :=
                    Character'Val (Buffer (Storage_Offset (I)));
               end loop;
               raise Rose.Interfaces.Objects.Invocation_Error with Message;
            end;
         end if;
         raise Rose.Interfaces.Objects.Invocation_Error
           with "command failed";
      end if;
   end Invoke;

   ----------------------
   -- Natural_Argument --
   ----------------------

   procedure Natural_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : Natural)
   is
   begin
      Add_Word
        (Call, Rose.Launch_Manifests.Word_Entry, Name,
         Rose.Words.Word (Value));
   end Natural_Argument;

   --------------------
   -- Natural_Result --
   --------------------

   function Natural_Result
     (Call : Launch_Call;
      Word : Positive)
      return Natural
   is
   begin
      if Word >= Rose.Invocation.Sent_Word_Count (Call.Params) then
         return 0;
      end if;
      return Natural
        (Call.Params.Data (Rose.Invocation.Parameter_Word_Index (Word)));
   end Natural_Result;

   ---------------------------
   -- Optional_Cap_Argument --
   ---------------------------

   procedure Optional_Cap_Argument
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Cap /= Rose.Capabilities.Null_Capability then
         Add_Cap (Call, Name, Cap);
      end if;
   end Optional_Cap_Argument;

   ------------------
   -- Release_Slot --
   ------------------

   procedure Release_Slot (Slot : Slot_Access) is
   begin
      Rose.Threads.Hold_Switching;
      Slot.In_Use := False;
      Rose.Threads.Release_Switching;
   end Release_Slot;

   -----------
   -- Start --
   -----------

   procedure Start
     (Call     : in out Launch_Call;
      Endpoint : Rose.Capabilities.Capability)
   is
   begin
      Call.Endpoint := Endpoint;
      Call.Caps := (others => Rose.Capabilities.Null_Capability);
      Call.Cap_Count := 0;
      Call.Words := (others => 0);
      Call.Word_Count := 0;
      if Call.Slot = null then
         Call.Slot := Claim_Slot;
      end if;
      Call.Slot.Items_Last := 0;
      Rose.Launch_Manifests.Clear (Call.Slot.Manifest);
   end Start;

   ---------------------
   -- String_Argument --
   ---------------------

   procedure String_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : String)
   is
   begin
      Rose.Launch_Manifests.Add
        (Call.Slot.Manifest, Rose.Launch_Manifests.String_Entry, Name);
      Add_Item (Call.Slot.Items, Call.Slot.Items_Last, Value);
   end String_Argument;

   --------------------------
   -- String_List_Argument --
   --------------------------

   procedure String_List_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : String_List)
   is
   begin
      Add_Word
        (Call, Rose.Launch_Manifests.List_Entry, Name,
         Rose.Words.Word (Length (Value)));
      for Index in 1 .. Length (Value) loop
         Add_Item
           (Call.Slot.Items, Call.Slot.Items_Last, Element (Value, Index));
      end loop;
   end String_List_Argument;

   -------------------
   -- String_Result --
   -------------------

   function String_Result
     (Call : Launch_Call;
      Item : Positive)
      return String
   is
   begin
      if Call.Slot = null then
         return "";
      end if;
      return Rose.Command_Line.Items.Element
        (Call.Slot.Buffer, First_Item => 1, Count => Item, Index => Item);
   end String_Result;

end Rose.Command_Line.Launch_Client;
