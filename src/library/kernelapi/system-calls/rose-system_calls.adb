with Rose.Signals;

package body Rose.System_Calls is

   Default_32_Bit : constant Boolean :=
                      Rose.Words.Word'Size = 32;

   type Local_Cap_Type is
     (Create_Endpoint, Rescind_Cap);

   Local_Cap     : array (Local_Cap_Type) of Rose.Capabilities.Capability :=
                                 (others => 0);
   --  The caps given to Use_Capabilities, or null.

   Local_Create_Signal : Rose.Capabilities.Capability := 0;
   --  The Create_Signal cap given to Use_Capabilities (#708).

   Local_Handle_Signal : Rose.Capabilities.Capability := 0;
   --  The Handle_Signal cap given to Use_Capabilities (#1075).

   Have_Invoke_Buffer : Boolean := False;
   Invoke_Buffer_Addr : System.Address := System.Null_Address;
   Invoke_Buffer_Len  : System.Storage_Elements.Storage_Count := 0;

   Local_Call_Hook : Call_Hook := null;
   --  The hook given to Set_Call_Hook, or null.

   procedure Send_Native_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word);

   function Create_Endpoint_Capability return Rose.Capabilities.Capability
   is (Local_Cap (Create_Endpoint));

   function Delete_Cap_Capability return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   function Rescind_Cap_Capability return Rose.Capabilities.Capability
   is (Local_Cap (Rescind_Cap));

   procedure Enter_Kernel
     (Item : aliased in out Rose.Invocation.Invocation_Record);
   pragma No_Inline (Enter_Kernel);
   pragma Machine_Attribute (Enter_Kernel, "noipa");
   --  Its body jumps to the system call page, which takes the address of
   --  Item from the stack, where a call puts it. Inlined, or cloned by
   --  GCC without the parameter that the body does not name, the jump
   --  would find whatever its caller has there (#399).

   procedure Report_No_Buffer
     (Params : in out Rose.Invocation.Invocation_Record);
   --  Fail the invocation in Params, which needs an invoke buffer that
   --  the process has not set up (#239).

   procedure Report_Too_Many_Words
     (Params : in out Rose.Invocation.Invocation_Record);
   --  Fail the invocation in Params, which already holds as many words
   --  as an invocation carries: the next one would wrap around and
   --  replace the first (#985).

   ------------------
   -- Ancestor_Cap --
   ------------------

   function Ancestor_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Ancestor      : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Initialize_Send (Params, Interface_Cap);
      Send_Endpoint (Params, Ancestor);
      Receive_Caps (Params, 1);
      Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Params.Caps (0);
   end Ancestor_Cap;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Interface_Cap : Rose.Capabilities.Capability;
      Ids           : Endpoint_Id_Array;
      Caps          : out Rose.Capabilities.Capability_Array;
      Error         : out Rose.Invocation.Invocation_Error)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
      Count  : constant Natural :=
                 Natural'Min (Natural'Min (Ids'Length, Caps'Length),
                              Rose.Invocation.Max_Bind_Ids);
   begin
      Caps := (others => Rose.Capabilities.Null_Capability);

      if Count = 0 then
         Error := Rose.Invocation.Request_Error;
         return;
      end if;

      Initialize_Send (Params, Interface_Cap);
      Params.Control.Flags (Rose.Invocation.Delete) := True;
      Params.Control.Flags (Rose.Invocation.Next_Slot) := True;
      for I in Ids'First .. Ids'First + Count - 1 loop
         Send_Endpoint (Params, Ids (I));
      end loop;
      Receive_Caps (Params, Count);
      Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         Error := Params.Control.Error;
         return;
      end if;

      Error := Rose.Invocation.OK;

      for I in Caps'First .. Caps'First + Count - 1 loop
         Caps (I) :=
           Rose.Invocation.Sent_Cap
             (Params,
              Rose.Invocation.Capability_Index (I - Caps'First));
      end loop;
   end Bind;

   ---------------
   -- Bind_Caps --
   ---------------

   procedure Bind_Caps
     (Interface_Cap : Rose.Capabilities.Capability;
      Ids           : Endpoint_Id_Array;
      Caps          : out Rose.Capabilities.Capability_Array)
   is
      use type Rose.Invocation.Invocation_Error;
      Count : constant Natural := Natural'Min (Ids'Length, Caps'Length);
      First : Natural := 0;
      Error : Rose.Invocation.Invocation_Error := Rose.Invocation.OK;
   begin
      Caps := (others => Rose.Capabilities.Null_Capability);
      while First < Count loop
         declare
            Last : constant Natural :=
                     Natural'Min (Count, First + Rose.Invocation.Max_Bind_Ids)
                     - 1;
         begin
            Bind (Interface_Cap,
                  Ids (Ids'First + First .. Ids'First + Last),
                  Caps (Caps'First + First .. Caps'First + Last),
                  Error);
            if Error /= Rose.Invocation.OK then
               Caps := (others => Rose.Capabilities.Null_Capability);
               return;
            end if;
            First := Last + 1;
         end;
      end loop;
   end Bind_Caps;

   ---------------
   -- Bound_Cap --
   ---------------

   function Bound_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      Caps : Rose.Capabilities.Capability_Array (1 .. 1);
   begin
      Bind_Caps (Interface_Cap, (1 => Id), Caps);
      return Caps (1);
   end Bound_Cap;

   --------------------
   -- Buffer_Address --
   --------------------

   function Buffer_Address return System.Address is
   begin
      return Invoke_Buffer_Addr;
   end Buffer_Address;

   -------------------
   -- Buffer_Length --
   -------------------

   function Buffer_Length return System.Storage_Elements.Storage_Count is
   begin
      return Invoke_Buffer_Len;
   end Buffer_Length;

   --------------------------
   -- Copy_Received_Buffer --
   --------------------------

   procedure Copy_Received_Buffer
     (Max_Bytes : System.Storage_Elements.Storage_Count;
      To        : System.Address)
   is
   begin
      if Have_Invoke_Buffer then
         declare
            use System.Storage_Elements;
            Last   : constant Storage_Count :=
              Storage_Count'Min (Max_Bytes, Invoke_Buffer_Len);
            Dest   : System.Storage_Elements.Storage_Array (1 .. Last);
            pragma Import (Ada, Dest);
            for Dest'Address use To;

            Src    : System.Storage_Elements.Storage_Array
              (1 .. Invoke_Buffer_Len);
            pragma Import (Ada, Src);
            for Src'Address use Invoke_Buffer_Addr;
         begin
            Dest := Src (1 .. Last);
         end;
      end if;
   end Copy_Received_Buffer;

   ------------------------
   -- Copy_Received_Caps --
   ------------------------

   function Copy_Received_Caps
     (Params    : Rose.Invocation.Invocation_Record;
      Start     : Rose.Invocation.Capability_Index;
      To        : in out Rose.Capabilities.Capability_Array)
      return Natural
   is
      Last : Natural := To'First - 1;
   begin

      if not Params.Control.Flags (Rose.Invocation.Send_Caps) then
         return 0;
      end if;

      for Index in Start .. Params.Control.Last_Sent_Cap loop
         exit when Last >= To'Last;
         Last := Last + 1;
         To (Last) := Params.Caps (Index);
      end loop;
      return Last;
   end Copy_Received_Caps;

   ------------------------
   -- Copy_Storage_Array --
   ------------------------

   procedure Copy_Storage_Array
     (Params    : Rose.Invocation.Invocation_Record;
      To        : out System.Storage_Elements.Storage_Array;
      Last      : out System.Storage_Elements.Storage_Count)
   is
      use System.Storage_Elements;
   begin
      Last := Storage_Count'Min (To'Length, Params.Buffer_Length);

      declare
         Source : Storage_Array (1 .. Last);
         pragma Import (Ada, Source);
         for Source'Address use Params.Buffer_Address;
      begin
         To := Source;
      end;
   end Copy_Storage_Array;

   ---------------
   -- Copy_Text --
   ---------------

   procedure Copy_Text
     (Params   : Rose.Invocation.Invocation_Record;
      Count    : Natural;
      To       : out String;
      Last     : out Natural)
   is
      Local_Buffer : System.Storage_Elements.Storage_Array
        (1 .. Invoke_Buffer_Len);
      pragma Import (Ada, Local_Buffer);
      for Local_Buffer'Address use Invoke_Buffer_Addr;
   begin
      if Params.Control.Flags (Rose.Invocation.Send_Buffer) then
         declare
            Text : String (1 .. Natural (Params.Buffer_Length));
            pragma Import (Ada, Text);
            for Text'Address use Params.Buffer_Address;
         begin
            Last := 0;
            for Ch of Text loop
               exit when Last >= To'Last;
               Last := Last + 1;
               To (Last) := Ch;
            end loop;
         end;
      else
         declare
            use System.Storage_Elements;
            Index : Storage_Offset := 0;
         begin
            Last := To'First - 1;
            for I in 1 .. Count loop
               exit when Index >= Invoke_Buffer_Len;
               exit when Last >= To'Last;
               Index := Index + 1;
               Last := Last + 1;
               To (Last) := Character'Val (Local_Buffer (Index));
            end loop;
         end;
      end if;
   end Copy_Text;

   -----------------------
   -- Create_Signal_Cap --
   -----------------------

   function Create_Signal_Cap
     (Bit : Natural)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Local_Create_Signal = 0 or else Bit not in 8 .. 31 then
         return Rose.Capabilities.Null_Capability;
      end if;

      Initialize_Send (Params, Local_Create_Signal);
      Send_Word (Params, Rose.Words.Word (Bit));
      Receive_Caps (Params, 1);
      Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Params.Caps (0);
   end Create_Signal_Cap;

   ------------------------------
   -- Create_Signal_Capability --
   ------------------------------

   function Create_Signal_Capability return Rose.Capabilities.Capability is
   begin
      return Local_Create_Signal;
   end Create_Signal_Capability;

   ---------------------
   -- Declare_Members --
   ---------------------

   procedure Declare_Members
     (Interface_Id : Rose.Objects.Endpoint_Id;
      Members      : Endpoint_Id_Array;
      Error        : out Rose.Invocation.Invocation_Error)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Create_Endpoint_Capability = Rose.Capabilities.Null_Capability then
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      --  The Create_Endpoint cap without Recv_Caps declares, and doesn't
      --  register (ADR 0075, section 2).

      Initialize_Send (Params, Create_Endpoint_Capability);
      Send_Endpoint (Params, Interface_Id);
      for I in Members'First
        .. Members'First
           + Natural'Min (Members'Length, Max_Declared_Members) - 1
      loop
         Send_Endpoint (Params, Members (I));
      end loop;
      Invoke_Capability (Params);

      Error :=
        (if Params.Control.Flags (Rose.Invocation.Error)
         then Params.Control.Error
         else Rose.Invocation.OK);
   end Declare_Members;

   ----------------
   -- Delete_Cap --
   ----------------

   procedure Delete_Cap (Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Cap /= 0 then
         Initialize_Send (Params, Cap);
         Params.Control.Flags (Rose.Invocation.Delete) := True;
         Invoke_Capability (Params);
      end if;
   end Delete_Cap;

   ------------------
   -- Enter_Kernel --
   ------------------

   procedure Enter_Kernel
     (Item : aliased in out Rose.Invocation.Invocation_Record)
   is separate;

   -------------------
   -- Expect_Buffer --
   -------------------

   procedure Expect_Buffer
     (Params : in out Rose.Invocation.Invocation_Record)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
   end Expect_Buffer;

   ---------------------
   -- Get_Buffer_Item --
   ---------------------

   function Get_Buffer_Item
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Positive)
      return Buffer_Item
   is
      use System.Storage_Elements;
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Buffer) then
         return (others => <>);
      end if;

      declare
         Buffer : Storage_Array (1 .. Params.Buffer_Length);
         pragma Import (Ada, Buffer);
         for Buffer'Address use Params.Buffer_Address;
         Next   : Storage_Offset := 1;
      begin
         for Item in 1 .. Index loop
            exit when Next + 3 > Buffer'Last;
            declare
               Length : Storage_Count := 0;
            begin
               for I in reverse Storage_Offset range 0 .. 3 loop
                  Length := Length * 256 + Storage_Count (Buffer (Next + I));
               end loop;

               exit when Length > Buffer'Last - Next - 3;

               --  The text follows the length. An empty last item's
               --  text would be just past the buffer, so its address
               --  is worked out, not taken from an element (#604).

               if Item = Index then
                  return (Address => Params.Buffer_Address + (Next + 3),
                          Length  => Length);
               end if;

               Next := Next + 4 + (Length + 3) / 4 * 4;
            end;
         end loop;
      end;

      return (others => <>);
   end Get_Buffer_Item;

   --------------------
   -- Get_Integer_32 --
   --------------------

   function Get_Integer_32
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Standard.Interfaces.Integer_32
   is
      use Rose.Words;
      use type Standard.Interfaces.Integer_32;
      Word : constant Word_32 := Get_Word_32 (Params, Index);
   begin
      --  A word above Integer_32'Last is negative: -Word is 2**32 - Word,
      --  and one less than that is the magnitude, less one, which cannot
      --  overflow.
      if Word <= 16#7FFF_FFFF# then
         return Standard.Interfaces.Integer_32 (Word);
      else
         return -Standard.Interfaces.Integer_32 (-Word - 1) - 1;
      end if;
   end Get_Integer_32;

   --------------------
   -- Get_Integer_64 --
   --------------------

   function Get_Integer_64
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Standard.Interfaces.Integer_64
   is
      use Rose.Words;
      use type Standard.Interfaces.Integer_64;
      Word : constant Word_64 := Get_Word_64 (Params, Index);
   begin
      if Word <= 16#7FFF_FFFF_FFFF_FFFF# then
         return Standard.Interfaces.Integer_64 (Word);
      else
         return -Standard.Interfaces.Integer_64 (-Word - 1) - 1;
      end if;
   end Get_Integer_64;

   -----------------
   -- Get_Word_32 --
   -----------------

   function Get_Word_32
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Rose.Words.Word_32
   is
   begin
      return Rose.Words.Word_32 (Rose.Invocation.Sent_Word (Params, Index));
   end Get_Word_32;

   -----------------
   -- Get_Word_64 --
   -----------------

   function Get_Word_64
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Rose.Words.Word_64
   is
      use Rose.Invocation;
      use Rose.Words;
   begin
      --  A word that wasn't sent reads as 0 (#892).

      if Default_32_Bit then
         return Word_64 (Sent_Word (Params, Index))
           + 2 ** 32 * Word_64 (Sent_Word (Params, Index + 1));
      else
         return Word_64 (Sent_Word (Params, Index));
      end if;
   end Get_Word_64;

   -------------------------
   -- Handle_Named_Signal --
   -------------------------

   function Handle_Named_Signal
     (Bit : Natural)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Local_Handle_Signal = 0 or else Bit > 7 then
         return False;
      end if;

      Initialize_Send (Params, Local_Handle_Signal);
      Send_Word (Params, Rose.Words.Word (Bit));
      Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error);
   end Handle_Named_Signal;

   ------------------------------
   -- Handle_Signal_Capability --
   ------------------------------

   function Handle_Signal_Capability return Rose.Capabilities.Capability
   is (Local_Handle_Signal);

   -----------------
   -- Have_Buffer --
   -----------------

   function Have_Buffer return Boolean is
   begin
      return Have_Invoke_Buffer;
   end Have_Buffer;

   -------------------------
   -- Ignore_Named_Signal --
   -------------------------

   function Ignore_Named_Signal
     (Bit : Natural)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Ignore_Operation : constant Rose.Words.Word := 2;
      --  The Handle_Signal cap's second word for ignoring a signal
      --  (Rose.Kernel.Capabilities.Meta.Ignore_Signal_Operation).
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Local_Handle_Signal = 0 or else Bit > 7 then
         return False;
      end if;

      Initialize_Send (Params, Local_Handle_Signal);
      Send_Word (Params, Rose.Words.Word (Bit));
      Send_Word (Params, Ignore_Operation);
      Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error);
   end Ignore_Named_Signal;

   --------------------------
   -- Initialize_Open_Call --
   --------------------------

   procedure Initialize_Open_Call
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   is
   begin
      Initialize_Send (Params, Cap);
      Params.Control.Flags (Rose.Invocation.Open_Call) := True;
   end Initialize_Open_Call;

   ------------------------
   -- Initialize_Receive --
   ------------------------

   procedure Initialize_Receive
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   is
      use Rose.Invocation;
   begin
      Params := (others => <>);
      Params.Control.Flags (Receive) := True;
      Params.Control.Flags (Block) := True;
      Params.Cap := Cap;
   end Initialize_Receive;

   ----------------------
   -- Initialize_Reply --
   ----------------------

   procedure Initialize_Reply
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   is
      use Rose.Invocation;
   begin
      Params := (others => <>);
      Params.Control.Flags (Reply) := True;
      Params.Cap := Cap;
   end Initialize_Reply;

   ---------------------
   -- Initialize_Send --
   ---------------------

   procedure Initialize_Send
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   is
      use Rose.Invocation;
   begin
      Params := (others => <>);
      Params.Control.Flags (Send) := True;
      Params.Control.Flags (Block) := True;
      Params.Control.Flags (Create_Reply_Cap) := True;
      Params.Cap := Cap;
   end Initialize_Send;

   ------------
   -- Invoke --
   ------------

   procedure Invoke
     (Cap       : Rose.Capabilities.Capability;
      Flags     : Invocation_Flag_Array;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array)
   is
      use Rose.Invocation;
      Params         : aliased Rose.Invocation.Invocation_Record;
      Has_Send_Words : constant Boolean := In_Words'Length > 0;
      Has_Send_Caps  : constant Boolean := In_Caps'Length > 0;
      Has_Recv_Words : constant Boolean := Out_Words'Length > 0;
      Has_Recv_Caps  : constant Boolean := Out_Caps'Length > 0;

      Last_Sent_Word : Parameter_Word_Index renames
                         Params.Control.Last_Sent_Word;
      Last_Sent_Cap  : Capability_Index renames
                         Params.Control.Last_Sent_Cap;
   begin
      Params.Cap := Cap;
      Params.Control.Flags := (Send_Words => Has_Send_Words,
                               Send_Caps  => Has_Send_Caps,
                               Recv_Words => Has_Recv_Words,
                               Recv_Caps  => Has_Recv_Caps,
                               others     => False);

      for Flag of Flags loop
         Params.Control.Flags (Flag) := True;
      end loop;

      if Has_Send_Words then
         Last_Sent_Word := Parameter_Word_Index'Last;
         for Value of In_Words loop
            Last_Sent_Word := Last_Sent_Word + 1;
            Params.Data (Last_Sent_Word) := Value;
         end loop;
      end if;

      if Has_Send_Caps then
         Last_Sent_Cap := Capability_Index'Last;
         for Value of In_Caps loop
            Last_Sent_Cap := Last_Sent_Cap + 1;
            Params.Caps (Last_Sent_Cap) := Value;
         end loop;
      end if;

      if Out_Words'Length > 0 then
         Params.Control.Last_Recv_Word :=
           Parameter_Word_Index (Out_Words'Length - 1);
      end if;

      if Out_Caps'Length > 0 then
         Params.Control.Last_Recv_Cap :=
           Capability_Index (Out_Caps'Length - 1);
      end if;

      Rose.System_Calls.Invoke_Capability (Params);

      if Out_Words'Length > 0 and then Params.Control.Flags (Send_Words) then
         declare
            Word_Index : Parameter_Word_Index := 0;
         begin
            for I in Out_Words'Range loop
               Out_Words (I) := Params.Data (Word_Index);
               Word_Index := Word_Index + 1;
               exit when Word_Index > Params.Control.Last_Sent_Word;
            end loop;
         end;
      end if;

      if Out_Caps'Length > 0 and then Params.Control.Flags (Send_Caps) then
         declare
            Cap_Index : Capability_Index := 0;
         begin
            for Cap of Out_Caps loop
               Cap := Params.Caps (Cap_Index);
               Cap_Index := Cap_Index + 1;
               exit when Cap_Index > Params.Control.Last_Sent_Cap;
            end loop;
         end;
      end if;

   end Invoke;

   --------------------------
   -- Invoke_Blocking_Send --
   --------------------------

   procedure Invoke_Blocking_Send
     (Cap       : Rose.Capabilities.Capability;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array)
   is
      use Rose.Invocation;
   begin
      Invoke (Cap, (Send, Block, Create_Reply_Cap),
              In_Words, In_Caps, Out_Words, Out_Caps);
   end Invoke_Blocking_Send;

   -----------------------
   -- Invoke_Capability --
   -----------------------

   procedure Invoke_Capability
     (Item : aliased in out Rose.Invocation.Invocation_Record)
   is
      use type Rose.Invocation.Invocation_Error;
   begin
      if Item.Control.Flags (Rose.Invocation.Error)
        and then Item.Control.Error in Rose.Invocation.No_Invoke_Buffer
                             | Rose.Invocation.Buffer_Too_Small
                             | Rose.Invocation.Too_Many_Capabilities
                             | Rose.Invocation.Too_Many_Words
      then
         return;
      end if;

      if Local_Call_Hook /= null
        and then Item.Control.Flags (Rose.Invocation.Send)
        and then Item.Control.Flags (Rose.Invocation.Block)
        and then Item.Control.Flags (Rose.Invocation.Create_Reply_Cap)
        and then not Item.Control.Flags (Rose.Invocation.Receive)
        and then not Item.Control.Flags (Rose.Invocation.Reply)
        and then not Item.Control.Flags (Rose.Invocation.Open_Call)
      then
         declare
            Handled : Boolean;
         begin
            Local_Call_Hook (Item, Handled);
            if Handled then
               return;
            end if;
         end;
      end if;

      Enter_Kernel (Item);
   end Invoke_Capability;

   ------------------
   -- Invoke_Reply --
   ------------------

   procedure Invoke_Reply
     (Cap       : Rose.Capabilities.Capability;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array)
   is
      use Rose.Invocation;
   begin
      Invoke (Cap, (1 => Reply), In_Words, In_Caps, Out_Words, Out_Caps);
   end Invoke_Reply;

   ---------------
   -- Next_Slot --
   ---------------

   function Next_Slot
     (After : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Initialize_Send (Params, After);
      Params.Control.Flags (Rose.Invocation.Next_Slot) := True;
      Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Rose.Capabilities.Capability (Params.Data (0));
   end Next_Slot;

   --------------------
   -- Receive_Buffer --
   --------------------

   procedure Receive_Buffer
     (Params : in out Rose.Invocation.Invocation_Record)
   is
   begin
      Receive_Buffer (Params, Invoke_Buffer_Len);
   end Receive_Buffer;

   --------------------
   -- Receive_Buffer --
   --------------------

   procedure Receive_Buffer
     (Params     : in out Rose.Invocation.Invocation_Record;
      Max_Length : System.Storage_Elements.Storage_Count)
   is
   begin
      if Have_Invoke_Buffer then
         Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
         Params.Control.Flags (Rose.Invocation.Writable_Buffer) := True;
         Params.Buffer_Address := Invoke_Buffer_Addr;
         Params.Buffer_Length :=
           System.Storage_Elements.Storage_Count'Min
             (Invoke_Buffer_Len, Max_Length);

         declare
            Local_Buffer : System.Storage_Elements.Storage_Array
              (1 .. Invoke_Buffer_Len);
            pragma Import (Ada, Local_Buffer);
            for Local_Buffer'Address use Invoke_Buffer_Addr;
         begin
            Local_Buffer := (others => 0);
         end;
      else
         Report_No_Buffer (Params);
      end if;
   end Receive_Buffer;

   ------------------
   -- Receive_Caps --
   ------------------

   procedure Receive_Caps
     (Params : in out Rose.Invocation.Invocation_Record;
      Count  : Natural)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Recv_Caps) := Count > 0;
      if Count > 0 then
         Params.Control.Last_Recv_Cap :=
           Rose.Invocation.Capability_Index (Count - 1);
      end if;
   end Receive_Caps;

   -------------------
   -- Receive_Words --
   -------------------

   procedure Receive_Words
     (Params : in out Rose.Invocation.Invocation_Record;
      Count  : Natural)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Recv_Words) := Count > 0;
      if Count > 0 then
         Params.Control.Last_Recv_Word :=
           Rose.Invocation.Parameter_Word_Index (Count - 1);
      end if;
   end Receive_Words;

   ----------------------
   -- Report_No_Buffer --
   ----------------------

   procedure Report_No_Buffer
     (Params : in out Rose.Invocation.Invocation_Record)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Error) := True;
      Params.Control.Error := Rose.Invocation.No_Invoke_Buffer;

      --  Invoke_Capability does not enter the kernel with this error, but
      --  a caller that does gets Invalid_Capability, not a panic.
      Params.Cap := 0;
   end Report_No_Buffer;

   ---------------------------
   -- Report_Too_Many_Words --
   ---------------------------

   procedure Report_Too_Many_Words
     (Params : in out Rose.Invocation.Invocation_Record)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Error) := True;
      Params.Control.Error := Rose.Invocation.Too_Many_Words;
      Params.Cap := 0;
   end Report_Too_Many_Words;

   -----------------
   -- Rescind_Cap --
   -----------------

   procedure Rescind_Cap (Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Cap /= 0 and then Rescind_Cap_Capability /= 0 then
         Initialize_Send (Params, Rescind_Cap_Capability);
         Send_Cap (Params, Cap);
         Invoke_Capability (Params);
      end if;
   end Rescind_Cap;

   -----------------
   -- Send_Buffer --
   -----------------

   procedure Send_Buffer
     (Params   : in out Rose.Invocation.Invocation_Record;
      Bytes    : System.Storage_Elements.Storage_Count;
      Buffer   : System.Address;
      Writable : Boolean)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
      Params.Control.Flags (Rose.Invocation.Writable_Buffer) := Writable;
      Params.Buffer_Address := Buffer;
      Params.Buffer_Length := Bytes;
   end Send_Buffer;

   --------------
   -- Send_Cap --
   --------------

   procedure Send_Cap
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   is
      use type Rose.Invocation.Capability_Index;
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Caps) then
         Params.Control.Flags (Rose.Invocation.Send_Caps) := True;
         Params.Control.Last_Sent_Cap := 0;
      elsif Params.Control.Last_Sent_Cap
        = Rose.Invocation.Capability_Index'Last
      then

         --  The index would wrap around and replace the first cap.

         Params.Control.Flags (Rose.Invocation.Error) := True;
         Params.Control.Error := Rose.Invocation.Too_Many_Capabilities;
         Params.Cap := 0;
         return;
      else
         Params.Control.Last_Sent_Cap :=
           Params.Control.Last_Sent_Cap + 1;
      end if;
      Params.Caps (Params.Control.Last_Sent_Cap) := Cap;
   end Send_Cap;

   ---------------
   -- Send_Caps --
   ---------------

   procedure Send_Caps
     (Params : in out Rose.Invocation.Invocation_Record;
      Caps   : Rose.Capabilities.Capability_Array)
   is
      Per_Call : constant := Rose.Invocation.Max_Capabilities;
      Next     : Natural := Caps'First;
   begin
      while Caps'Last - Next + 1 > Per_Call loop
         declare
            Part : aliased Rose.Invocation.Invocation_Record;
         begin
            Initialize_Send (Part, Params.Cap);
            Part.Control.Flags (Rose.Invocation.Continued) := True;
            for Cap of Caps (Next .. Next + Per_Call - 1) loop
               Send_Cap (Part, Cap);
            end loop;
            Invoke_Capability (Part);
            if Part.Control.Flags (Rose.Invocation.Error) then
               Params.Control.Flags (Rose.Invocation.Error) := True;
               Params.Control.Error := Part.Control.Error;
               Params.Cap := 0;
               return;
            end if;
         end;
         Next := Next + Per_Call;
      end loop;

      for Cap of Caps (Next .. Caps'Last) loop
         Send_Cap (Params, Cap);
      end loop;
   end Send_Caps;

   -------------------
   -- Send_Endpoint --
   -------------------

   procedure Send_Endpoint
     (Params   : in out Rose.Invocation.Invocation_Record;
      Endpoint : Rose.Objects.Endpoint_Id)
   is
   begin
      Rose.Invocation.Send_Object_Id
        (Params, Rose.Objects.Object_Id (Endpoint));
   end Send_Endpoint;

   ----------------
   -- Send_Error --
   ----------------

   procedure Send_Error
     (Params : in out Rose.Invocation.Invocation_Record;
      Error  : Rose.Invocation.Invocation_Error)
   is
   begin
      Params.Control.Flags (Rose.Invocation.Error) := True;
      Params.Control.Error := Error;
   end Send_Error;

   ---------------------
   -- Send_Integer_32 --
   ---------------------

   procedure Send_Integer_32
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Standard.Interfaces.Integer_32)
   is
   begin
      Send_Word (Params, Rose.Words.Word_32'Mod (Value));
   end Send_Integer_32;

   ---------------------
   -- Send_Integer_64 --
   ---------------------

   procedure Send_Integer_64
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Standard.Interfaces.Integer_64)
   is
   begin
      Send_Word (Params, Rose.Words.Word_64'Mod (Value));
   end Send_Integer_64;

   ----------------------
   -- Send_Native_Word --
   ----------------------

   procedure Send_Native_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word)
   is
      use type Rose.Invocation.Parameter_Word_Index;
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Words) then
         Params.Control.Flags (Rose.Invocation.Send_Words) := True;
         Params.Control.Last_Sent_Word := 0;
      elsif Params.Control.Last_Sent_Word
        = Rose.Invocation.Parameter_Word_Index'Last
      then
         Report_Too_Many_Words (Params);
         return;
      else
         Params.Control.Last_Sent_Word :=
           Params.Control.Last_Sent_Word + 1;
      end if;

      Params.Data (Params.Control.Last_Sent_Word) := Value;
   end Send_Native_Word;

   --------------------
   -- Send_Object_Id --
   --------------------

   procedure Send_Object_Id
     (Params : in out Rose.Invocation.Invocation_Record;
      Oid    : Rose.Objects.Object_Id)
   is
   begin
      Rose.Invocation.Send_Object_Id (Params, Oid);
   end Send_Object_Id;

   ------------------------
   -- Send_Storage_Array --
   ------------------------

   procedure Send_Storage_Array
     (Params   : in out Rose.Invocation.Invocation_Record;
      Storage  : System.Storage_Elements.Storage_Array;
      Writable : Boolean)
   is
   begin
      if Have_Invoke_Buffer then
         declare
            Local_Buffer : System.Storage_Elements.Storage_Array
              (1 .. Invoke_Buffer_Len);
            pragma Import (Ada, Local_Buffer);
            for Local_Buffer'Address use Invoke_Buffer_Addr;
         begin
            Local_Buffer := (others => 0);
            Local_Buffer (1 .. Storage'Length) := Storage;
            Send_Buffer (Params, Storage'Length,
                         Local_Buffer'Address, Writable);
         end;
      else
         Report_No_Buffer (Params);
      end if;
   end Send_Storage_Array;

   -----------------------
   -- Send_Storage_Item --
   -----------------------

   procedure Send_Storage_Item
     (Params  : in out Rose.Invocation.Invocation_Record;
      Storage : System.Storage_Elements.Storage_Array)
   is
      use System.Storage_Elements;
      Start  : constant Storage_Offset := Params.Buffer_Length;
      Length : constant Storage_Count := Storage'Length;
      Size   : constant Storage_Count := 4 + (Length + 3) / 4 * 4;
   begin
      if not Have_Invoke_Buffer then
         Report_No_Buffer (Params);
         return;
      elsif Params.Control.Flags (Rose.Invocation.Error) then
         return;
      elsif Size > Invoke_Buffer_Len - Start then
         Params.Control.Flags (Rose.Invocation.Error) := True;
         Params.Control.Error := Rose.Invocation.Buffer_Too_Small;
         Params.Cap := 0;
         return;
      end if;

      declare
         Local_Buffer : Storage_Array (1 .. Invoke_Buffer_Len);
         pragma Import (Ada, Local_Buffer);
         for Local_Buffer'Address use Invoke_Buffer_Addr;
         Rest         : Storage_Count := Length;
      begin
         for I in Storage_Offset range 1 .. 4 loop
            Local_Buffer (Start + I) := Storage_Element (Rest mod 256);
            Rest := Rest / 256;
         end loop;
         Local_Buffer (Start + 5 .. Start + 4 + Length) := Storage;
         Local_Buffer (Start + 5 + Length .. Start + Size) := (others => 0);
      end;

      Params.Buffer_Length := Start + Size;
   end Send_Storage_Item;

   -------------------------
   -- Send_Storage_Offset --
   -------------------------

   procedure Send_Storage_Offset
     (Params : in out Rose.Invocation.Invocation_Record;
      Offset : System.Storage_Elements.Storage_Offset)
   is
   begin
      Send_Word (Params, Rose.Words.Word (Offset));
   end Send_Storage_Offset;

   ---------------
   -- Send_Text --
   ---------------

   procedure Send_Text
     (Params : in out Rose.Invocation.Invocation_Record;
      Text   : String)
   is
   begin
      if Have_Invoke_Buffer then
         Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
         Params.Buffer_Address := Invoke_Buffer_Addr;
         Params.Buffer_Length :=
           System.Storage_Elements.Storage_Count (Text'Length);

         declare
            use System.Storage_Elements;
            Last         : Storage_Count := 0;
            Local_Buffer : System.Storage_Elements.Storage_Array
              (1 .. Invoke_Buffer_Len);
            pragma Import (Ada, Local_Buffer);
            for Local_Buffer'Address use Invoke_Buffer_Addr;
         begin
            Local_Buffer := (others => 0);
            for Ch of Text loop
               Last := Last + 1;
               Local_Buffer (Last) := Character'Pos (Ch);
            end loop;
         end;
      else
         Report_No_Buffer (Params);
      end if;
   end Send_Text;

   --------------------
   -- Send_Text_Item --
   --------------------

   procedure Send_Text_Item
     (Params : in out Rose.Invocation.Invocation_Record;
      Text   : String)
   is
      use System.Storage_Elements;
      Storage : Storage_Array (1 .. Text'Length);
      pragma Import (Ada, Storage);
      for Storage'Address use Text'Address;
   begin
      Send_Storage_Item (Params, Storage);
   end Send_Text_Item;

   ---------------
   -- Send_Word --
   ---------------

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word)
   is
   begin
      Send_Native_Word (Params, Value);
   end Send_Word;

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Natural)
   is
   begin
      Send_Native_Word (Params, Rose.Words.Word (Value));
   end Send_Word;

   ---------------
   -- Send_Word --
   ---------------

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word_64)
   is
      use Rose.Words;
   begin
      if Default_32_Bit then
         Send_Native_Word (Params, Word (Value mod 2 ** 32));
         Send_Native_Word (Params, Word (Value / 2 ** 32));
      else
         Send_Native_Word (Params, Rose.Words.Word (Value));
      end if;
   end Send_Word;

   ---------------
   -- Send_Word --
   ---------------

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word_32)
   is
      use type Rose.Invocation.Parameter_Word_Index;
   begin
      if Default_32_Bit then
         if not Params.Control.Flags (Rose.Invocation.Send_Words) then
            Params.Control.Flags (Rose.Invocation.Send_Words) := True;
            Params.Control.Last_Sent_Word := 0;
         elsif Params.Control.Last_Sent_Word
           = Rose.Invocation.Parameter_Word_Index'Last
         then
            Report_Too_Many_Words (Params);
            return;
         else
            Params.Control.Last_Sent_Word :=
              Params.Control.Last_Sent_Word + 1;
         end if;

         Params.Data (Params.Control.Last_Sent_Word) :=
           Rose.Words.Word (Value);
      else
         Send_Word (Params, Rose.Words.Word_64 (Value));
      end if;
   end Send_Word;

   -------------------
   -- Set_Call_Hook --
   -------------------

   procedure Set_Call_Hook (Hook : Call_Hook) is
   begin
      Local_Call_Hook := Hook;
   end Set_Call_Hook;

   -----------------
   -- Start_Items --
   -----------------

   procedure Start_Items
     (Params : in out Rose.Invocation.Invocation_Record)
   is
   begin
      if Have_Invoke_Buffer then
         Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
         Params.Buffer_Address := Invoke_Buffer_Addr;
         Params.Buffer_Length := 0;
      else
         Report_No_Buffer (Params);
      end if;
   end Start_Items;

   ------------------
   -- Suspend_Self --
   ------------------

   function Suspend_Self return Boolean is
      use type Rose.Capabilities.Capability;
      Suspend_Operation : constant Rose.Words.Word := 3;
      --  The Handle_Signal cap's second word for suspending the caller
      --  (Rose.Kernel.Capabilities.Meta.Suspend_Signal_Operation).
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Local_Handle_Signal = 0 then
         return False;
      end if;

      Initialize_Send (Params, Local_Handle_Signal);
      Send_Word (Params, Rose.Words.Word (Rose.Signals.Stop_Signal));
      Send_Word (Params, Suspend_Operation);
      Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error);
   end Suspend_Self;

   --------------------
   -- Take_Interrupt --
   --------------------

   function Take_Interrupt return Boolean is
      use type Rose.Capabilities.Capability;
      use type Rose.Words.Word;
      Take_Operation : constant Rose.Words.Word := 1;
      --  The Handle_Signal cap's second word for taking a pending
      --  signal (Rose.Kernel.Capabilities.Meta.Take_Signal_Operation).
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Local_Handle_Signal = 0 then
         return False;
      end if;

      Initialize_Send (Params, Local_Handle_Signal);
      Send_Word (Params, Rose.Words.Word (Rose.Signals.Interrupt_Signal));
      Send_Word (Params, Take_Operation);
      Receive_Words (Params, 1);
      Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Data (0) /= 0;
   end Take_Interrupt;

   ----------------
   -- Use_Buffer --
   ----------------

   procedure Use_Buffer
     (Buffer_Address : System.Address;
      Buffer_Size    : System.Storage_Elements.Storage_Count)
   is
      use type System.Address;
      use type System.Storage_Elements.Storage_Count;
   begin
      Invoke_Buffer_Addr := Buffer_Address;
      Invoke_Buffer_Len := Buffer_Size;
      Have_Invoke_Buffer := Buffer_Address /= System.Null_Address
        and then Buffer_Size > 0;
   end Use_Buffer;

   ----------------------
   -- Use_Capabilities --
   ----------------------

   procedure Use_Capabilities
     (Create_Endpoint, Delete_Cap, Rescind_Cap : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability;
      Create_Signal : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability;
      Handle_Signal : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability)
   is

      procedure Use_Cap
        (Cap : Rose.Capabilities.Capability;
         Cap_Type : Local_Cap_Type);

      -------------
      -- Use_Cap --
      -------------

      procedure Use_Cap
        (Cap      : Rose.Capabilities.Capability;
         Cap_Type : Local_Cap_Type)
      is
         use type Rose.Capabilities.Capability;
      begin
         if Cap /= 0 then
            Local_Cap (Cap_Type) := Cap;
         end if;
      end Use_Cap;

      pragma Unreferenced (Delete_Cap);
      --  Retired (#1023): a program built for 0.4.0 may still give it.

      use type Rose.Capabilities.Capability;
   begin
      Use_Cap (Create_Endpoint, Rose.System_Calls.Create_Endpoint);
      Use_Cap (Rescind_Cap, Rose.System_Calls.Rescind_Cap);
      if Create_Signal /= 0 then
         Local_Create_Signal := Create_Signal;
      end if;
      if Handle_Signal /= 0 then
         Local_Handle_Signal := Handle_Signal;
      end if;
   end Use_Capabilities;

end Rose.System_Calls;
