with System;

with Rose.Capabilities;
with Rose.Capabilities.Layout;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Rose.Kernel.Cap_Slots;

package Rose.Kernel.Cap_Tables
  with SPARK_Mode
is

   pragma Assertion_Policy (Ignore);
   --  The contracts are proved (make prove), not executed.

   pragma Unevaluated_Use_Of_Old (Allow);

   use type Rose.Words.Word_64;

   --  The capabilities of one process (ADR 0023).  A capability is a
   --  number from 1 to Max_Capability_Index, and is active from Create to
   --  Delete.  Its layout, and whether it is active, are held in a page:
   --  the pages of a table are allocated by whoever has the table, as it
   --  needs them, with Set_Page, and are read and written in the page,
   --  with nothing between, through Rose.Kernel.Cap_Slots.  Only a number
   --  whose page has been set can be active, so a table takes pages only
   --  for the capabilities it holds (#1465).
   --
   --  There is no output, and nothing here knows of a process.  Reporting
   --  that a table is full, and allocating a page, are done by
   --  Rose.Kernel.Processes, which has the functions that take a process
   --  id.
   --
   --  What is proved of it is in the contracts, and in the invariant of the
   --  table: Last_Cap is at most Max_Capability_Index, and no two pages
   --  are the same page.

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Rescinded_Count;
   use type System.Address;
   use type Rose.Capabilities.Layout.Capability_Layout;

   Capabilities_Per_Page : constant :=
                             Rose.Kernel.Cap_Slots.Capabilities_Per_Page;

   subtype Capability_Page is Rose.Kernel.Cap_Slots.Capability_Page;

   Max_Capability_Pages : constant := Rose.Limits.Cap_Page_Quota;
   --  The pages a process's table can have: the quota for now, until a
   --  process's bank pays for them (ADR 0014/0015, #1440).

   Max_Capability_Index : constant :=
                            Capabilities_Per_Page * Max_Capability_Pages - 1;
   --  The numbers 0 to this are the ones that have a slot, and 0 has none
   --  of its own (it is no capability).

   pragma Compile_Time_Error
     (Max_Capability_Index /= Rose.Limits.Max_Process_Caps,
      "Rose.Limits.Max_Process_Caps does not match the capability pages");

   subtype Capability_Number is
     Rose.Capabilities.Capability range 1 .. Max_Capability_Index;

   type Capability_Page_Count is range 0 .. Max_Capability_Pages;
   subtype Capability_Page_Index is Capability_Page_Count range
     1 .. Capability_Page_Count'Last;

   function Page_Index
     (Cap : Rose.Capabilities.Capability)
      return Capability_Page_Index
   is (Capability_Page_Count (Natural (Cap) / Capabilities_Per_Page) + 1)
   with Pre => Cap <= Max_Capability_Index;
   --  The page that holds the layout of Cap.

   function Slot_Of
     (Cap : Rose.Capabilities.Capability)
      return Rose.Kernel.Cap_Slots.Slot_Index
   is (Cap mod Capabilities_Per_Page + 1);
   --  Where in its page.

   type Cap_Table is private;
   --  A table that is all zeros is empty, which is how a process's entry
   --  starts out (see Rose.Kernel.Processes.Release_Entry).

   function Last_Cap
     (Table : Cap_Table)
      return Rose.Capabilities.Capability;
   --  The highest number that has been in use.

   function Has_Page
     (Table : Cap_Table;
      Page  : Capability_Page_Index)
      return Boolean;

   function Page_Address
     (Table : Cap_Table;
      Page  : Capability_Page_Index)
      return System.Address;
   --  The address of the page, or System.Null_Address if there is none.

   function Has_Slot
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
      return Boolean;
   --  There is a place for the layout of Cap, which is when it has a number
   --  and its page has been set.

   function Is_Active_In
     (Table  : Cap_Table;
      Cap    : Rose.Capabilities.Capability;
      Memory : Rose.Kernel.Cap_Slots.Memory_Image)
      return Boolean
   with Ghost;
   --  Whether Cap is in use, in a memory: it has a slot, and its bit is
   --  set.

   function Is_Active
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
      return Boolean
   with Global => (Input => Rose.Kernel.Cap_Slots.Slot_Memory),
        Post   => Is_Active'Result
                  = Is_Active_In (Table, Cap, Rose.Kernel.Cap_Slots.Image);
   --  Cap is in use.  This is False for 0, for a number that is greater
   --  than Max_Capability_Index, and for one whose page is not set.

   function Layout_In
     (Table  : Cap_Table;
      Cap    : Rose.Capabilities.Capability;
      Memory : Rose.Kernel.Cap_Slots.Memory_Image)
      return Rose.Capabilities.Layout.Capability_Layout
   with Ghost;
   --  What the layout of Cap is, in a memory.

   function Rescinded
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Rose.Capabilities.Layout.Capability_Layout
   is (Header  =>
         (Cap_Type         => Layout.Header.Cap_Type,
          Single_Use       => Layout.Header.Single_Use,
          Read_Access      => Layout.Header.Read_Access,
          Write_Access     => Layout.Header.Write_Access,
          Execution_Access => Layout.Header.Execution_Access,
          Rescinded_Count  => Layout.Header.Rescinded_Count + 1,
          Endpoint         => Layout.Header.Endpoint,
          Derivation       => Layout.Header.Derivation),
       Payload => Layout.Payload)
   with Ghost;
   --  Layout, with one more rescind.

   function With_Identifier
     (Layout     : Rose.Capabilities.Layout.Capability_Layout;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Layout.Capability_Layout
   is (if Rose.Capabilities.Layout.Has_Identifier (Layout.Header.Cap_Type)
       then (Header  => Layout.Header,
             Payload =>
               Rose.Capabilities.Layout.Process_Payload
                 (Layout.Payload, Identifier))
       else Layout)
   with Ghost;
   --  Layout, with another identifier, if it is a kind of capability that
   --  has one (Rose.Capabilities.Layout.Has_Identifier). The identifier
   --  is the top half of the payload (#1228).

   --  Whether a capability is still valid after the capability that it is
   --  checked against has been rescinded.

   function Same_Count
     (Source : Rose.Capabilities.Layout.Capability_Layout;
      Send   : Rose.Capabilities.Layout.Capability_Layout)
      return Boolean
   is (Source.Header.Rescinded_Count = Send.Header.Rescinded_Count);
   --  A call through Source, to an endpoint whose own capability is Send,
   --  is valid.

   function Count_After
     (Count    : Rose.Objects.Rescinded_Count;
      Rescinds : Rose.Words.Word_64)
      return Rose.Objects.Rescinded_Count
   is (Count + Rose.Objects.Rescinded_Count
                 (Rescinds mod Rose.Objects.Rescinded_Count'Modulus))
   with Ghost;
   --  The count of a capability that has been rescinded Rescinds times.

   procedure Lemma_Rescind_Invalidates
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
   with Ghost,
        Post => not Same_Count (Layout, Rescinded (Layout));
   --  A capability that is rescinded is not valid.

   procedure Lemma_Count_Wraps
     (Count    : Rose.Objects.Rescinded_Count;
      Rescinds : Rose.Words.Word_64)
   with Ghost,
        Post => (Count_After (Count, Rescinds) = Count)
                = (Rescinds mod Rose.Objects.Rescinded_Count'Modulus = 0);
   --  ... unless the count has gone all the way round, which is after a
   --  multiple of Rescinded_Count'Modulus rescinds: 2 ** 32 since #1228,
   --  2 ** 20 before.

   procedure Set_Page
     (Table   : in out Cap_Table;
      Page    : Capability_Page_Index;
      Address : System.Address)
   with Global => (Proof_In => Cap_Slots.Slot_Memory),
        Pre    => Address /= System.Null_Address
                  and then not Has_Page (Table, Page)
                  and then (for all P in Capability_Page_Index =>
                              Page_Address (Table, P) /= Address)
                  and then (for all S in Cap_Slots.Slot_Index =>
                              not Cap_Slots.Active_Value
                                    (Cap_Slots.Image, Address, S)),
        Post   => Page_Address (Table, Page) = Address
                  and then (for all P in Capability_Page_Index =>
                              (if P /= Page
                               then Page_Address (Table, P)
                                    = Page_Address (Table'Old, P)))
                  and then Last_Cap (Table) = Last_Cap (Table'Old)
                  and then (for all C in Capability_Number =>
                              Is_Active_In (Table, C, Cap_Slots.Image)
                              = Is_Active_In
                                  (Table'Old, C, Cap_Slots.Image));
   --  Give the table a page, in which no capability is in use: a page of
   --  zeros, as the kernel heap gives.  No capability comes into use.

   function Layout
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
      return Rose.Capabilities.Layout.Capability_Layout
   with Post => Layout'Result
                = Layout_In (Table, Cap, Rose.Kernel.Cap_Slots.Image);
   --  The layout of Cap, which is the empty layout if it was never set,
   --  and if there is no page for it, or no number.  It does not need the
   --  page to have been set.

   procedure Set
     (Table  : Cap_Table;
      Cap    : Rose.Capabilities.Capability;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
   with Post => Layout_In (Table, Cap, Cap_Slots.Image)
                  = (if Is_Active_In (Table, Cap, Cap_Slots.Image'Old)
                     then Layout
                     else Layout_In (Table, Cap, Cap_Slots.Image'Old))
                and then (for all C in Capability_Number =>
                            (if C /= Cap
                             then Layout_In (Table, C, Cap_Slots.Image)
                                  = Layout_In
                                      (Table, C, Cap_Slots.Image'Old))
                            and then Is_Active_In (Table, C, Cap_Slots.Image)
                                     = Is_Active_In
                                         (Table, C, Cap_Slots.Image'Old));
   --  Set the layout of Cap.  It does nothing if Cap is not in use, so a
   --  number that is not a capability is never written.  No other
   --  capability changes, and none comes into use or goes out of it.

   procedure Rescind
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
   with Post => Layout_In (Table, Cap, Cap_Slots.Image)
                  = (if Is_Active_In (Table, Cap, Cap_Slots.Image'Old)
                     then Rescinded
                            (Layout_In (Table, Cap, Cap_Slots.Image'Old))
                     else Layout_In (Table, Cap, Cap_Slots.Image'Old))
                and then (for all C in Capability_Number =>
                            (if C /= Cap
                             then Layout_In (Table, C, Cap_Slots.Image)
                                  = Layout_In
                                      (Table, C, Cap_Slots.Image'Old))
                            and then Is_Active_In (Table, C, Cap_Slots.Image)
                                     = Is_Active_In
                                         (Table, C, Cap_Slots.Image'Old));
   --  Add one to the rescinded count of Cap, which makes every capability
   --  that was checked against it as it was invalid.  It does nothing if
   --  Cap is not in use.

   procedure Set_Identifier
     (Table      : Cap_Table;
      Cap        : Rose.Capabilities.Capability;
      Identifier : Rose.Objects.Capability_Identifier)
   with Post => Layout_In (Table, Cap, Cap_Slots.Image)
                  = (if Is_Active_In (Table, Cap, Cap_Slots.Image'Old)
                     then With_Identifier
                            (Layout_In (Table, Cap, Cap_Slots.Image'Old),
                             Identifier)
                     else Layout_In (Table, Cap, Cap_Slots.Image'Old))
                and then (for all C in Capability_Number =>
                            (if C /= Cap
                             then Layout_In (Table, C, Cap_Slots.Image)
                                  = Layout_In
                                      (Table, C, Cap_Slots.Image'Old))
                            and then Is_Active_In (Table, C, Cap_Slots.Image)
                                     = Is_Active_In
                                         (Table, C, Cap_Slots.Image'Old));
   --  Give Cap another identifier.  It does nothing if Cap is not in use.

   procedure Create
     (Table : in out Cap_Table;
      Cap   : out Rose.Capabilities.Capability)
   with Post => Last_Cap (Table) >= Last_Cap (Table'Old)
                and then (for all P in Capability_Page_Index =>
                            Page_Address (Table, P)
                            = Page_Address (Table'Old, P))
                and then (for all C in Capability_Number =>
                            Layout_In (Table, C, Cap_Slots.Image)
                            = Layout_In (Table'Old, C, Cap_Slots.Image'Old))
                and then
                  (if Cap /= 0
                   then Cap in Capability_Number
                        and then Cap <= Last_Cap (Table)
                        and then Has_Slot (Table, Cap)
                        and then not Is_Active_In
                                       (Table'Old, Cap, Cap_Slots.Image'Old)
                        and then Is_Active_In (Table, Cap, Cap_Slots.Image)
                        and then (for all C in 1 .. Cap - 1 =>
                                    (if Has_Slot (Table'Old, C)
                                     then Is_Active_In
                                            (Table'Old, C,
                                             Cap_Slots.Image'Old)))
                        and then (for all C in Capability_Number =>
                                    (if C /= Cap
                                     then Is_Active_In
                                            (Table, C, Cap_Slots.Image)
                                          = Is_Active_In
                                              (Table'Old, C,
                                               Cap_Slots.Image'Old)))
                   else (for all C in Capability_Number =>
                           (if Has_Slot (Table'Old, C)
                            then Is_Active_In
                                   (Table'Old, C, Cap_Slots.Image'Old))
                           and then Is_Active_In (Table, C, Cap_Slots.Image)
                                    = Is_Active_In
                                        (Table'Old, C,
                                         Cap_Slots.Image'Old)));
   --  The lowest number that has a slot and is not in use, which is now in
   --  use, or 0 if there is none: then every capability with a slot is in
   --  use, and the caller can set another page.  Its layout is whatever it
   --  was: Delete empties it.

   procedure Delete
     (Table : in out Cap_Table;
      Cap   : Rose.Capabilities.Capability)
   with Post => not Is_Active_In (Table, Cap, Cap_Slots.Image)
                and then Last_Cap (Table) = Last_Cap (Table'Old)
                and then (for all P in Capability_Page_Index =>
                            Page_Address (Table, P)
                            = Page_Address (Table'Old, P))
                and then Layout_In (Table, Cap, Cap_Slots.Image)
                         = (if Is_Active_In
                                 (Table'Old, Cap, Cap_Slots.Image'Old)
                            then Rose.Capabilities.Layout.Empty_Capability
                            else Layout_In
                                   (Table'Old, Cap, Cap_Slots.Image'Old))
                and then (for all C in Capability_Number =>
                            (if C /= Cap
                             then Is_Active_In (Table, C, Cap_Slots.Image)
                                  = Is_Active_In
                                      (Table'Old, C, Cap_Slots.Image'Old)
                                  and then Layout_In
                                             (Table, C, Cap_Slots.Image)
                                           = Layout_In
                                               (Table'Old, C,
                                                Cap_Slots.Image'Old)));
   --  Empty the layout of Cap, and take it out of use.  It does nothing
   --  if Cap is not in use.

   procedure Set_Last_Cap
     (Table : in out Cap_Table;
      Last  : Rose.Capabilities.Capability)
   with Global => (Proof_In => Cap_Slots.Slot_Memory),
        Pre    => Last in Last_Cap (Table) .. Max_Capability_Index,
        Post   => Last_Cap (Table) = Last
                  and then (for all P in Capability_Page_Index =>
                              Page_Address (Table, P)
                              = Page_Address (Table'Old, P))
                  and then (for all C in Capability_Number =>
                              Is_Active_In (Table, C, Cap_Slots.Image)
                              = Is_Active_In
                                  (Table'Old, C, Cap_Slots.Image));
   --  For a restore, which puts the capabilities back at their numbers.

   procedure Activate
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
   with Pre  => Cap in 1 .. Last_Cap (Table)
                and then Has_Slot (Table, Cap),
        Post => Is_Active_In (Table, Cap, Cap_Slots.Image)
                and then (for all C in Capability_Number =>
                            Layout_In (Table, C, Cap_Slots.Image)
                            = Layout_In (Table, C, Cap_Slots.Image'Old)
                            and then
                              (if C /= Cap
                               then Is_Active_In (Table, C, Cap_Slots.Image)
                                    = Is_Active_In
                                        (Table, C, Cap_Slots.Image'Old)));
   --  Put Cap in use, with the layout that it has.  Set_Last_Cap, and
   --  Set_Page for its page, come first.

private

   type Capability_Page_Array is
     array (Capability_Page_Index) of System.Address;

   type Cap_Table is
      record
         Last_Cap  : Rose.Capabilities.Capability := 0;
         Cap_Pages : Capability_Page_Array :=
                       (others => System.Null_Address);
      end record
   with Type_Invariant => Consistent (Cap_Table);

   function Consistent (Table : Cap_Table) return Boolean
   is (Table.Last_Cap <= Max_Capability_Index
       and then (for all P in Capability_Page_Index =>
                   (for all Q in Capability_Page_Index =>
                      (if P /= Q
                       and then Table.Cap_Pages (P) /= System.Null_Address
                       then Table.Cap_Pages (P) /= Table.Cap_Pages (Q)))));

   function Last_Cap
     (Table : Cap_Table)
      return Rose.Capabilities.Capability
   is (Table.Last_Cap);

   function Has_Page
     (Table : Cap_Table;
      Page  : Capability_Page_Index)
      return Boolean
   is (Table.Cap_Pages (Page) /= System.Null_Address);

   function Page_Address
     (Table : Cap_Table;
      Page  : Capability_Page_Index)
      return System.Address
   is (Table.Cap_Pages (Page));

   function Has_Slot
     (Table : Cap_Table;
      Cap   : Rose.Capabilities.Capability)
      return Boolean
   is (Cap in Capability_Number
       and then Has_Page (Table, Page_Index (Cap)));

   function Is_Active_In
     (Table  : Cap_Table;
      Cap    : Rose.Capabilities.Capability;
      Memory : Rose.Kernel.Cap_Slots.Memory_Image)
      return Boolean
   is (Has_Slot (Table, Cap)
       and then Rose.Kernel.Cap_Slots.Active_Value
                  (Memory,
                   Page_Address (Table, Page_Index (Cap)),
                   Slot_Of (Cap)));

   function Layout_In
     (Table  : Cap_Table;
      Cap    : Rose.Capabilities.Capability;
      Memory : Rose.Kernel.Cap_Slots.Memory_Image)
      return Rose.Capabilities.Layout.Capability_Layout
   is (if Has_Slot (Table, Cap)
       then Rose.Kernel.Cap_Slots.Value
              (Memory,
               Page_Address (Table, Page_Index (Cap)),
               Slot_Of (Cap))
       else Rose.Capabilities.Layout.Empty_Capability);

end Rose.Kernel.Cap_Tables;
