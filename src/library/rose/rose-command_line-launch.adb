with Ada.Text_IO;

with Rose.Capabilities.Standard;
with Rose.Clock;
with Rose.Command_Arguments;
with Rose.Command_Line.Items;
with Rose.File_Streams;
with Rose.Last_Chance;
with Rose.Launch_Manifests.Bindings;
with Rose.Local_Zone;
with Rose.Paths;
with Rose.Random_Service;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Timer;

package body Rose.Command_Line.Launch is

   use System.Storage_Elements;

   Reply_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The reply cap of the launch invocation, until the command replies.

   Lent_Address : System.Address := System.Null_Address;
   Lent_Length  : Storage_Count := 0;
   --  The buffer that the caller lent writable with the launch
   --  invocation, for the reply's text. The kernel keeps it mapped until
   --  the command replies to the caller.

   --  The command's declared names (the Declare_ procedures), and for
   --  each, where the command reads it, and its default. A process
   --  receives one launch call, so these are the package's own, which
   --  also keeps them off the main's stack.

   Declared : Rose.Launch_Manifests.Bindings.Declarations;

   type Declared_Place is
      record
         Place         : Natural := 0;
         --  The cap index, the data word, or the (first) item.
         Count_Word    : Natural := 0;
         --  For a list, the data word of its number of strings.
         Default_Word  : Rose.Words.Word := 0;
         Default_First : Positive := 1;
         Default_Last  : Natural := 0;
         --  For a string, its default, in Defaults.
      end record;

   Places : array (1 .. Rose.Launch_Manifests.Max_Entries)
     of Declared_Place;

   Received_Caps : array (1 .. Rose.Launch_Manifests.Max_Entries)
     of Rose.Capabilities.Capability :=
       (others => Rose.Capabilities.Null_Capability);
   --  For each declared cap, the cap that the launch call sent for it,
   --  which Declared_Cap gives (#1038).

   Defaults        : String (1 .. 1024);
   Defaults_Length : Natural := 0;

   Received        : Launch_Buffer;
   Received_Length : Storage_Count := 0;
   --  The buffer of the call, as it was sent.

   procedure Add_Declaration
     (Kind     : Rose.Launch_Manifests.Entry_Kind;
      Name     : String;
      Place    : Declared_Place;
      Required : Boolean);

   procedure Add_Item
     (Buffer : in out Launch_Buffer;
      Last   : in out Storage_Count;
      Value  : String);
   --  Add Value to the items in Buffer (1 .. Last), if it fits.

   function Item_Count
     (Buffer : Storage_Array)
      return Natural;
   --  The number of whole items in Buffer.

   procedure Bind (Call : in out Launch_Call);
   --  Bind the names of the call that Receive has received to their
   --  declared places, or raise Command_Failed.

   procedure Write_Lent (Text : Storage_Array);
   --  Write Text at the start of the lent buffer.

   Completed : constant Rose.Words.Word := 0;
   Failed    : constant Rose.Words.Word := 1;

   procedure Reply
     (Status  : Rose.Words.Word;
      Message : String);
   --  Reply to the launch invocation, if that has not been done.

   procedure Set_Word
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Rose.Words.Word);

   procedure Finish_Output;
   --  End the last line of standard output and standard error, if the
   --  command left one open, and flush them. Ada.Text_IO otherwise ends
   --  that line when it closes the files at the end of the program, after
   --  the reply has let the caller go on, so the line terminator would
   --  come after whatever the caller writes next, such as petal's prompt
   --  (#784).

   procedure Report_Failure (Message : String);
   --  Fail the launch invocation with Message: the handler of unhandled
   --  exceptions.

   ---------------------
   -- Add_Declaration --
   ---------------------

   procedure Add_Declaration
     (Kind     : Rose.Launch_Manifests.Entry_Kind;
      Name     : String;
      Place    : Declared_Place;
      Required : Boolean)
   is
   begin
      Rose.Launch_Manifests.Bindings.Add (Declared, Kind, Name, Required);
      Places (Rose.Launch_Manifests.Bindings.Count (Declared)) := Place;
   end Add_Declaration;

   --------------
   -- Add_Item --
   --------------

   procedure Add_Item
     (Buffer : in out Launch_Buffer;
      Last   : in out Storage_Count;
      Value  : String)
   is
      Length : constant Storage_Count := Value'Length;
      Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
      Rest   : Storage_Count := Length;
   begin
      if Last + Size > Max_Buffer_Length then
         return;
      end if;

      --  The length, little-endian, then the text, then padding.

      for I in Storage_Offset range 1 .. 4 loop
         Buffer (Last + I) := Storage_Element (Rest mod 256);
         Rest := Rest / 256;
      end loop;
      for I in Value'Range loop
         Buffer (Last + 5 + Storage_Offset (I - Value'First)) :=
           Character'Pos (Value (I));
      end loop;
      Buffer (Last + 5 + Length .. Last + Size) := (others => 0);
      Last := Last + Size;
   end Add_Item;

   ----------
   -- Bind --
   ----------

   procedure Bind (Call : in out Launch_Call) is
      use Rose.Launch_Manifests;
      use Rose.Launch_Manifests.Bindings;
      use type Rose.Words.Word;

      Items_Sent : constant Natural :=
        Item_Count (Received (1 .. Received_Length));

      function Received_Item (Index : Positive) return String
      is (Rose.Command_Line.Items.Element
            (Received (1 .. Received_Length), 1, Items_Sent, Index));

      Manifest   : constant String :=
        (if Items_Sent = 0 then "" else Received_Item (1));
      Words_Sent : constant Natural :=
        Rose.Invocation.Sent_Word_Count (Call.Params);
      Words      : Word_Values := (others => 0);
      Result     : Binding;
      Last_Item  : Natural := 0;
      Sent_Caps  : constant Argument_Cap_Array := Call.Argument_Caps;
   begin
      for I in 0 .. Natural'Min (Words_Sent, Max_Words) - 1 loop
         declare
            Value : constant Rose.Words.Word :=
              Call.Params.Data (Rose.Invocation.Parameter_Word_Index (I));
         begin
            Words (I) :=
              (if Value > Rose.Words.Word (Natural'Last)
               then Natural'Last
               else Natural (Value));
         end;
      end loop;

      Rose.Launch_Manifests.Bindings.Bind
        (Declared   => Declared,
         Manifest   => Manifest,
         Cap_Count  => Call.Argument_Count,
         Words      => Words,
         Word_Count => Words_Sent,
         Item_Count => Items_Sent,
         Result     => Result);

      if Result.Status /= Bound then
         raise Command_Failed with Message (Declared, Manifest, Result);
      end if;

      for Index in 0 .. Call.Argument_Count - 1 loop
         if Result.Unknown_Caps (Index) then
            Rose.System_Calls.Delete_Cap (Sent_Caps (Index));
         end if;
      end loop;

      Call.Argument_Caps := (others => Rose.Capabilities.Null_Capability);
      Call.Argument_Count := 0;
      Call.Words := (others => 0);

      for Index in 1 .. Count (Declared) loop
         declare
            Sent_At : Sent_Place renames Result.Places (Index);
            Place   : Declared_Place renames Places (Index);
         begin
            case Kind (Declared, Index) is
               when Cap_Entry =>
                  if Sent_At.Sent then
                     Call.Argument_Caps (Place.Place) :=
                       Sent_Caps (Sent_At.Index);
                     Received_Caps (Index) := Sent_Caps (Sent_At.Index);
                  end if;
                  Call.Argument_Count :=
                    Natural'Max (Call.Argument_Count, Place.Place + 1);

               when Word_Entry =>
                  Call.Words (Place.Place) :=
                    (if Sent_At.Sent
                     then Call.Params.Data
                       (Rose.Invocation.Parameter_Word_Index
                          (Sent_At.Index))
                     else Place.Default_Word);

               when List_Entry =>
                  Call.Words (Place.Count_Word) :=
                    Rose.Words.Word (Sent_At.Count);
                  Last_Item := Natural'Max (Last_Item, Place.Place);

               when String_Entry =>
                  Last_Item := Natural'Max (Last_Item, Place.Place);
            end case;
         end;
      end loop;

      --  The strings in the order of their declared items, then the
      --  strings of a list, from its first item.

      Call.Buffer_Length := 0;
      for Item in 1 .. Last_Item loop
         for Index in 1 .. Count (Declared) loop
            declare
               Sent_At : Sent_Place renames Result.Places (Index);
               Place   : Declared_Place renames Places (Index);
            begin
               if Place.Place = Item then
                  case Kind (Declared, Index) is
                     when String_Entry =>
                        Add_Item
                          (Call.Buffer, Call.Buffer_Length,
                           (if Sent_At.Sent
                            then Received_Item (Sent_At.Index)
                            else Defaults (Place.Default_First
                                           .. Place.Default_Last)));

                     when List_Entry =>
                        for List_Item in 1 .. Sent_At.Count loop
                           Add_Item
                             (Call.Buffer, Call.Buffer_Length,
                              Received_Item (Sent_At.Index + List_Item - 1));
                        end loop;

                     when Cap_Entry | Word_Entry =>
                        null;
                  end case;
               end if;
            end;
         end loop;
      end loop;
   end Bind;

   ----------------------
   -- Boolean_Argument --
   ----------------------

   function Boolean_Argument
     (Call : Launch_Call;
      Word : Natural)
      return Boolean
   is
      use type Rose.Words.Word;
   begin
      return Call.Words (Word) /= 0;
   end Boolean_Argument;

   --------------------
   -- Boolean_Result --
   --------------------

   procedure Boolean_Result
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Boolean)
   is
   begin
      Set_Word (Call, Word, (if Value then 1 else 0));
   end Boolean_Result;

   ------------------
   -- Cap_Argument --
   ------------------

   function Cap_Argument
     (Call  : Launch_Call;
      Index : Natural)
      return Rose.Capabilities.Capability
   is
   begin
      --  A cap that was not sent is the null cap, as for the Previous
      --  argument of a replaceable server that is started fresh (#865).

      if Index >= Call.Argument_Count then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Call.Argument_Caps (Index);
   end Cap_Argument;

   ----------------
   -- Cap_Result --
   ----------------

   procedure Cap_Result
     (Call  : in out Launch_Call;
      Index : Natural;
      Cap   : Rose.Capabilities.Capability)
   is
   begin
      if Index < Max_Result_Caps then
         Call.Result_Caps (Index) := Cap;
         Call.Cap_Count := Natural'Max (Call.Cap_Count, Index + 1);
      end if;
   end Cap_Result;

   --------------
   -- Complete --
   --------------

   procedure Complete (Call : in out Launch_Call) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Reply_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Finish_Output;

      if Rose.Command_Arguments.Exit_Status /= 0 then
         Fail
           (Call,
            "exit status"
            & Integer'Image (Rose.Command_Arguments.Exit_Status));
         return;
      end if;

      Rose.System_Calls.Initialize_Reply (Params, Reply_Cap);
      Rose.System_Calls.Send_Word (Params, Completed);
      for Value of Call.Result_Words (1 .. Call.Word_Count) loop
         Rose.System_Calls.Send_Word (Params, Value);
      end loop;
      for Cap of Call.Result_Caps (0 .. Call.Cap_Count - 1) loop
         Rose.System_Calls.Send_Cap (Params, Cap);
      end loop;
      if Call.Results_Length > 0
        and then Call.Results_Length <= Lent_Length
      then
         Write_Lent (Call.Results (1 .. Call.Results_Length));
      end if;
      Reply_Cap := Rose.Capabilities.Null_Capability;
      Rose.System_Calls.Invoke_Capability (Params);
   end Complete;

   ---------------------
   -- Declare_Boolean --
   ---------------------

   procedure Declare_Boolean
     (Call : in out Launch_Call;
      Name : String;
      Word : Natural)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.Word_Entry, Name,
         (Place => Word, others => <>),
         Required => True);
   end Declare_Boolean;

   ---------------------
   -- Declare_Boolean --
   ---------------------

   procedure Declare_Boolean
     (Call    : in out Launch_Call;
      Name    : String;
      Word    : Natural;
      Default : Boolean)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.Word_Entry, Name,
         (Place        => Word,
          Default_Word => (if Default then 1 else 0),
          others       => <>),
         Required => False);
   end Declare_Boolean;

   -----------------
   -- Declare_Cap --
   -----------------

   procedure Declare_Cap
     (Call     : in out Launch_Call;
      Name     : String;
      Index    : Natural;
      Required : Boolean := False)
   is
      pragma Unreferenced (Call);
   begin
      if Index >= Max_Argument_Caps then
         raise Constraint_Error with "too many caps declared";
      end if;
      Add_Declaration
        (Rose.Launch_Manifests.Cap_Entry, Name,
         (Place => Index, others => <>),
         Required);
   end Declare_Cap;

   ------------------
   -- Declare_List --
   ------------------

   procedure Declare_List
     (Call       : in out Launch_Call;
      Name       : String;
      First_Item : Positive;
      Count_Word : Natural)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.List_Entry, Name,
         (Place => First_Item, Count_Word => Count_Word, others => <>),
         Required => False);
   end Declare_List;

   ---------------------
   -- Declare_Natural --
   ---------------------

   procedure Declare_Natural
     (Call : in out Launch_Call;
      Name : String;
      Word : Natural)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.Word_Entry, Name,
         (Place => Word, others => <>),
         Required => True);
   end Declare_Natural;

   ---------------------
   -- Declare_Natural --
   ---------------------

   procedure Declare_Natural
     (Call    : in out Launch_Call;
      Name    : String;
      Word    : Natural;
      Default : Natural)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.Word_Entry, Name,
         (Place        => Word,
          Default_Word => Rose.Words.Word (Default),
          others       => <>),
         Required => False);
   end Declare_Natural;

   --------------------
   -- Declare_String --
   --------------------

   procedure Declare_String
     (Call : in out Launch_Call;
      Name : String;
      Item : Positive)
   is
      pragma Unreferenced (Call);
   begin
      Add_Declaration
        (Rose.Launch_Manifests.String_Entry, Name,
         (Place => Item, others => <>),
         Required => True);
   end Declare_String;

   --------------------
   -- Declare_String --
   --------------------

   procedure Declare_String
     (Call    : in out Launch_Call;
      Name    : String;
      Item    : Positive;
      Default : String)
   is
      pragma Unreferenced (Call);
      Last : constant Natural := Defaults_Length + Default'Length;
   begin
      if Last > Defaults'Last then
         raise Constraint_Error with "string defaults too long";
      end if;
      Defaults (Defaults_Length + 1 .. Last) := Default;
      Add_Declaration
        (Rose.Launch_Manifests.String_Entry, Name,
         (Place         => Item,
          Default_First => Defaults_Length + 1,
          Default_Last  => Last,
          others        => <>),
         Required => False);
      Defaults_Length := Last;
   end Declare_String;

   ------------------
   -- Declared_Cap --
   ------------------

   function Declared_Cap
     (Index : Positive)
      return Rose.Capabilities.Capability
   is
   begin
      if Rose.Launch_Manifests.Bindings.Kind (Declared, Index)
        in Rose.Launch_Manifests.Cap_Entry
      then
         return Received_Caps (Index);
      else
         return Rose.Capabilities.Null_Capability;
      end if;
   end Declared_Cap;

   --------------------
   -- Declared_Count --
   --------------------

   function Declared_Count return Natural is
   begin
      return Rose.Launch_Manifests.Bindings.Count (Declared);
   end Declared_Count;

   -------------------
   -- Declared_Name --
   -------------------

   function Declared_Name (Index : Positive) return String is
   begin
      return Rose.Launch_Manifests.Bindings.Name (Declared, Index);
   end Declared_Name;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Call    : in out Launch_Call;
      Message : String)
   is
      pragma Unreferenced (Call);
   begin
      Finish_Output;
      Reply (Failed, Message);
   end Fail;

   -------------------
   -- Finish_Output --
   -------------------

   procedure Finish_Output is

      procedure Finish (File : Ada.Text_IO.File_Type);

      ------------
      -- Finish --
      ------------

      procedure Finish (File : Ada.Text_IO.File_Type) is
         use type Ada.Text_IO.Positive_Count;
      begin
         if Ada.Text_IO.Col (File) /= 1 then
            Ada.Text_IO.New_Line (File);
         end if;
         Ada.Text_IO.Flush (File);
      exception
         when others =>
            --  The command's work is done, and the stream may have gone:
            --  closing the file at the end of the program would not
            --  report an error either.
            null;
      end Finish;

   begin
      Finish (Ada.Text_IO.Standard_Output);
      Finish (Ada.Text_IO.Standard_Error);

      --  Files the command opened by name and didn't close are released
      --  without a commit, before its caller goes on (ADR 0045, section
      --  5).

      Rose.File_Streams.Release_All;
   end Finish_Output;

   ----------------
   -- Item_Count --
   ----------------

   function Item_Count
     (Buffer : Storage_Array)
      return Natural
   is
      Offset : Storage_Offset := Buffer'First;
      Count  : Natural := 0;
      Length : Storage_Count;
   begin
      while Buffer'Last - Offset + 1 >= 4 loop
         Length := Storage_Count (Buffer (Offset))
           + Storage_Count (Buffer (Offset + 1)) * 2 ** 8
           + Storage_Count (Buffer (Offset + 2)) * 2 ** 16
           + Storage_Count (Buffer (Offset + 3)) * 2 ** 24;
         exit when Length > Buffer'Last - Offset + 1 - 4;
         Count := Count + 1;
         Offset := Offset + 4 + (Length + 3) / 4 * 4;
      end loop;
      return Count;
   end Item_Count;

   ----------------------
   -- Launch_Reply_Cap --
   ----------------------

   function Launch_Reply_Cap return Rose.Capabilities.Capability is
   begin
      return Reply_Cap;
   end Launch_Reply_Cap;

   ----------------------
   -- Natural_Argument --
   ----------------------

   function Natural_Argument
     (Call : Launch_Call;
      Word : Natural)
      return Natural
   is
   begin
      return Natural (Call.Words (Word));
   end Natural_Argument;

   --------------------
   -- Natural_Result --
   --------------------

   procedure Natural_Result
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Natural)
   is
   begin
      Set_Word (Call, Word, Rose.Words.Word (Value));
   end Natural_Result;

   -------------
   -- Receive --
   -------------

   procedure Receive (Call : in out Launch_Call) is
      use type Rose.Capabilities.Capability;
      Too_Many : Boolean := False;
   begin
      Rose.Standard_Streams.Set;
      Call.Argument_Count := 0;

      loop
         Rose.System_Calls.Initialize_Receive
           (Call.Params, Rose.Capabilities.Standard.Command_Endpoint_Cap);
         Rose.System_Calls.Expect_Buffer (Call.Params);
         Rose.System_Calls.Receive_Words
           (Call.Params,
            Natural (Rose.Invocation.Parameter_Word_Index'Last) + 1);
         Rose.System_Calls.Receive_Caps
           (Call.Params, Rose.Invocation.Max_Capabilities);
         Rose.System_Calls.Invoke_Capability (Call.Params);

         for I in 0 .. Rose.Invocation.Sent_Cap_Count (Call.Params) - 1 loop
            declare
               Cap : constant Rose.Capabilities.Capability :=
                 Call.Params.Caps (Rose.Invocation.Capability_Index (I));
            begin
               if Call.Argument_Count < Max_Argument_Caps then
                  Call.Argument_Caps (Call.Argument_Count) := Cap;
                  Call.Argument_Count := Call.Argument_Count + 1;
               else
                  Too_Many := True;
                  Rose.System_Calls.Delete_Cap (Cap);
               end if;
            end;
         end loop;

         exit when not Call.Params.Control.Flags
           (Rose.Invocation.Continued);

         --  The first parts of a call with more than four caps (#234).

         declare
            Reply : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Reply
              (Reply, Call.Params.Reply_Cap);
            Rose.System_Calls.Invoke_Capability (Reply);
         end;
      end loop;

      Received_Length := 0;
      if Call.Params.Control.Flags (Rose.Invocation.Send_Buffer) then
         Received_Length :=
           Storage_Count'Min (Call.Params.Buffer_Length, Max_Buffer_Length);
         declare
            Buffer : constant Storage_Array (1 .. Received_Length)
              with Import, Address => Call.Params.Buffer_Address;
         begin
            Received (1 .. Received_Length) := Buffer;
         end;

         if Call.Params.Control.Flags (Rose.Invocation.Writable_Buffer) then
            Lent_Address := Call.Params.Buffer_Address;
            Lent_Length := Call.Params.Buffer_Length;
         end if;
      end if;

      Reply_Cap := Call.Params.Reply_Cap;
      if Reply_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Last_Chance.Set_Handler (Report_Failure'Access);
      end if;

      if Too_Many then
         raise Command_Failed with
           "the launch call has more than"
           & Integer'Image (Max_Argument_Caps) & " caps";
      end if;

      Bind (Call);
   end Receive;

   -----------
   -- Reply --
   -----------

   procedure Reply
     (Status  : Rose.Words.Word;
      Message : String)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Reply_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.System_Calls.Initialize_Reply (Params, Reply_Cap);
      Rose.System_Calls.Send_Word (Params, Status);
      if Message'Length > 0 and then Lent_Length > 0 then
         declare
            Length : constant Storage_Count :=
              Storage_Count'Min (Message'Length, Lent_Length);
            Text   : constant Storage_Array (1 .. Message'Length)
              with Import, Address => Message'Address;
         begin
            Write_Lent (Text (1 .. Length));
            Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Length));
         end;
      end if;
      Reply_Cap := Rose.Capabilities.Null_Capability;
      Rose.System_Calls.Invoke_Capability (Params);
   end Reply;

   --------------------
   -- Report_Failure --
   --------------------

   procedure Report_Failure (Message : String) is
   begin
      Rose.File_Streams.Release_All;
      Reply (Failed, Message);
   end Report_Failure;

   ----------------------
   -- Set_Command_Line --
   ----------------------

   procedure Set_Command_Line
     (Name      : String;
      Arguments : String_List := Empty_List)
   is
   begin
      Rose.Command_Arguments.Set_Command_Name (Name);
      for Index in 1 .. Length (Arguments) loop
         Rose.Command_Arguments.Add_Argument (Element (Arguments, Index));
      end loop;
   end Set_Command_Line;

   --------------
   -- Set_Word --
   --------------

   procedure Set_Word
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Rose.Words.Word)
   is
   begin
      if Word <= Max_Result_Words then
         Call.Result_Words (Word) := Value;
         Call.Word_Count := Natural'Max (Call.Word_Count, Word);
      end if;
   end Set_Word;

   ---------------------
   -- String_Argument --
   ---------------------

   function String_Argument
     (Call : Launch_Call;
      Item : Positive)
      return String
   is
      All_Items : constant String_List :=
        (Buffer        => Call.Buffer'Address,
         Buffer_Length => Call.Buffer_Length,
         First_Item    => 1,
         Count         => Item);
   begin
      return Element (All_Items, Item);
   end String_Argument;

   --------------------------
   -- String_List_Argument --
   --------------------------

   function String_List_Argument
     (Call       : Launch_Call;
      First_Item : Positive;
      Count_Word : Natural)
      return String_List
   is
   begin
      return (Buffer        => Call.Buffer'Address,
              Buffer_Length => Call.Buffer_Length,
              First_Item    => First_Item,
              Count         => Natural_Argument (Call, Count_Word));
   end String_List_Argument;

   -------------------
   -- String_Result --
   -------------------

   procedure String_Result
     (Call  : in out Launch_Call;
      Item  : Positive;
      Value : String)
   is
      pragma Unreferenced (Item);
      Length : constant Storage_Count := Value'Length;
      Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
      Rest   : Storage_Count := Length;
      First  : constant Storage_Offset := Call.Results_Length;
   begin
      if First + Size > Max_Buffer_Length then
         return;
      end if;

      --  The length, little-endian, then the text, then padding.

      for I in Storage_Offset range 1 .. 4 loop
         Call.Results (First + I) := Storage_Element (Rest mod 256);
         Rest := Rest / 256;
      end loop;
      for I in Value'Range loop
         Call.Results (First + 5 + Storage_Offset (I - Value'First)) :=
           Character'Pos (Value (I));
      end loop;
      Call.Results (First + 5 + Length .. First + Size) := (others => 0);
      Call.Results_Length := First + Size;
   end String_Result;

   -----------------
   -- Use_Library --
   -----------------

   procedure Use_Library
     (Call         : Launch_Call;
      Package_Name : String;
      Cap_Index    : Natural)
   is
   begin
      Rose.Paths.Use_Library (Package_Name, Cap_Argument (Call, Cap_Index));
   end Use_Library;

   --------------
   -- Use_Role --
   --------------

   procedure Use_Role
     (Call      : Launch_Call;
      Name      : String;
      Cap_Index : Natural)
   is
      function Named (Role : String) return Boolean;
      --  Name is Role, in any case: the IDL's names are not case
      --  sensitive.

      -----------
      -- Named --
      -----------

      function Named (Role : String) return Boolean is
         function Lower (Ch : Character) return Character
         is (if Ch in 'A' .. 'Z'
             then Character'Val (Character'Pos (Ch) + 32)
             else Ch);
      begin
         if Name'Length /= Role'Length then
            return False;
         end if;
         for I in Role'Range loop
            if Lower (Role (I))
              /= Lower (Name (Name'First + (I - Role'First)))
            then
               return False;
            end if;
         end loop;
         return True;
      end Named;

   begin
      if Named ("Streams.Standard_Input") then
         Use_Standard_Input (Call, Cap_Index);
      elsif Named ("Streams.Standard_Output") then
         Use_Standard_Output (Call, Cap_Index);
      elsif Named ("Streams.Standard_Error") then
         Use_Standard_Error (Call, Cap_Index);
      elsif Named ("Time.Clock_Service") then

         --  Ada.Calendar.Clock reads the role's clock, so the command
         --  doesn't open it itself (#1455).

         declare
            use type Rose.Capabilities.Capability;
            Clock : constant Rose.Capabilities.Capability :=
                      Cap_Argument (Call, Cap_Index);
         begin
            if Clock /= Rose.Capabilities.Null_Capability then
               Rose.Clock.Open (Clock);
            end if;
         end;
      elsif Named ("Time.Timer_Service") then

         --  So is the timer, for delays (#363).

         declare
            use type Rose.Capabilities.Capability;
            Timer : constant Rose.Capabilities.Capability :=
                      Cap_Argument (Call, Cap_Index);
         begin
            if Timer /= Rose.Capabilities.Null_Capability then
               Rose.Timer.Open (Timer);
            end if;
         end;
      elsif Named ("Time.Zone_Service") then

         --  And Ada.Calendar's local time asks the role's zone (#2157).

         declare
            use type Rose.Capabilities.Capability;
            Zone : constant Rose.Capabilities.Capability :=
                     Cap_Argument (Call, Cap_Index);
         begin
            if Zone /= Rose.Capabilities.Null_Capability then
               Rose.Local_Zone.Open (Zone);
            end if;
         end;
      elsif Named ("Entropy.Random_Service") then

         --  Rose.Random and the seeds of Ada.Numerics' generators read the
         --  role's random driver, so the command doesn't open it itself
         --  (#1876).

         Rose.Random_Service.Open (Cap_Argument (Call, Cap_Index));
      elsif Named ("Caps.Create_Signal") then

         --  The timer of a delay signals the process through a signal
         --  cap that the run-time system makes with this one (#363).

         Rose.System_Calls.Use_Capabilities
           (Create_Signal => Cap_Argument (Call, Cap_Index));
      else
         Rose.Paths.Use_Role (Name, Cap_Argument (Call, Cap_Index));
      end if;
   end Use_Role;

   ------------------------
   -- Use_Standard_Error --
   ------------------------

   procedure Use_Standard_Error
     (Call      : Launch_Call;
      Cap_Index : Natural)
   is
   begin
      Rose.Standard_Streams.Set_Standard_Error
        (Cap_Argument (Call, Cap_Index));
   end Use_Standard_Error;

   ------------------------
   -- Use_Standard_Input --
   ------------------------

   procedure Use_Standard_Input
     (Call      : Launch_Call;
      Cap_Index : Natural)
   is
   begin
      Rose.Standard_Streams.Set_Standard_Input
        (Cap_Argument (Call, Cap_Index));
   end Use_Standard_Input;

   -------------------------
   -- Use_Standard_Output --
   -------------------------

   procedure Use_Standard_Output
     (Call      : Launch_Call;
      Cap_Index : Natural)
   is
   begin
      Rose.Standard_Streams.Set_Standard_Output
        (Cap_Argument (Call, Cap_Index));
   end Use_Standard_Output;

   ----------------
   -- Write_Lent --
   ----------------

   procedure Write_Lent (Text : Storage_Array) is
      Target : Storage_Array (1 .. Text'Length)
        with Import, Address => Lent_Address;
   begin
      Target := Text;
   end Write_Lent;

end Rose.Command_Line.Launch;
