with Ada_Text_IO;

with Rose.Account_Readings;
with Rose.Clock;
with Rose.Interfaces.Processes.Memory;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.Words;

package body Petal.Timing.Trees is

   use type Rose.Words.Word_16;
   use type Rose.Words.Word_64;

   package Readings renames Rose.Account_Readings;

   Buffer_Bytes : constant :=
     4096 / Readings.Trace_Record_Bytes * Readings.Trace_Record_Bytes;

   Buffer : Readings.Trace_Record_Array
     (1 .. Buffer_Bytes / Readings.Trace_Record_Bytes)
     with Alignment => 4096;
   --  A page of the trace at a time, at library level, as petal's stack
   --  is small.

   Max_Nodes : constant := 2048;

   type Node_Kind is (Process_Node, Call_Node, Fault_Node);

   type Node_Record is
      record
         Kind         : Node_Kind := Process_Node;
         Endpoint     : Rose.Words.Word_64 := 0;
         Parent       : Natural := 0;
         First_Child  : Natural := 0;
         Last_Child   : Natural := 0;
         Next_Sibling : Natural := 0;
         Root         : Natural := 0;
         Count        : Natural := 0;
         Total        : Rose.Words.Word_64 := 0;
         Own          : Rose.Words.Word_64 := 0;
         Made         : Boolean := False;
         Launched     : Natural := 0;
         Made_By      : Natural := 0;
      end record;
   --  A node of the tree. A process node is a root: Made if it was made
   --  into the account, which petal wasn't; Launched is its stage's index
   --  in Petal.Timing's launches, or 0; Made_By is the root that made it
   --  otherwise, or 0. A call or fault node is calls to Endpoint, Count of
   --  them, under Parent. Total is the cycles from each call to its end,
   --  and Own the cycles that its server ran for it; a root's Total is
   --  its Own and its children's Total.

   Nodes      : array (1 .. Max_Nodes) of Node_Record;
   Node_Count : Natural := 0;
   Full       : Boolean := False;
   --  Set when a node didn't fit: its calls went to its parent.

   type Slot_Record is
      record
         Root    : Natural := 0;
         Open    : Natural := 0;
         Started : Rose.Words.Word_64 := 0;
      end record;
   --  A process of the trace, by its number: its root, if it has one, and
   --  the call that it serves, since Started, or 0.

   Slots : array (Rose.Words.Word_16 range 0 .. 255) of Slot_Record;

   Petal_Root : Natural := 0;
   --  The root of the first process that was charged to the account and
   --  not made into it: petal, launching.

   Next_Launch : Natural := 0;
   --  The launches whose process has been named.

   procedure Add_Child (Parent, Child : Positive);
   --  Add Child to the end of Parent's children.

   function Context (Slot : Rose.Words.Word_16) return Natural;
   --  The node that Slot's work goes to: the call it serves, or its root,
   --  made as an unnamed root if it has none.

   function Label (Node : Positive) return String;
   --  The name of Node.

   function New_Node (Item : Node_Record) return Natural;
   --  Add Item as a node, and return it, or 0 if there is no room.

   procedure Put_Node (Node : Positive; Depth : Natural);
   --  Write Node at Depth, and then its children, largest first.

   procedure Take (Item : Readings.Trace_Record);
   --  Add Item to the tree.

   ---------------
   -- Add_Child --
   ---------------

   procedure Add_Child (Parent, Child : Positive) is
   begin
      Nodes (Child).Parent := Parent;
      Nodes (Child).Root := Nodes (Parent).Root;
      if Nodes (Parent).Last_Child = 0 then
         Nodes (Parent).First_Child := Child;
      else
         Nodes (Nodes (Parent).Last_Child).Next_Sibling := Child;
      end if;
      Nodes (Parent).Last_Child := Child;
   end Add_Child;

   -------------
   -- Context --
   -------------

   function Context (Slot : Rose.Words.Word_16) return Natural is
      Item : Slot_Record renames Slots (Slot mod 256);
   begin
      if Item.Open /= 0 then
         return Item.Open;
      elsif Item.Root = 0 then
         Item.Root := New_Node ((Count => 1, others => <>));
         if Item.Root /= 0 then
            Nodes (Item.Root).Root := Item.Root;
            if Petal_Root = 0 then
               Petal_Root := Item.Root;
            end if;
         end if;
      end if;
      return Item.Root;
   end Context;

   -----------
   -- Label --
   -----------

   function Label (Node : Positive) return String is
      Item : Node_Record renames Nodes (Node);

      function Count_Image return String;
      --  " ×Count", if there is more than one call.

      -----------------
      -- Count_Image --
      -----------------

      function Count_Image return String is
         Image : constant String := Natural'Image (Item.Count);
         Times : constant String :=
           Character'Val (16#C3#) & Character'Val (16#97#);
      begin
         return (if Item.Count > 1
                 then " " & Times & Image (Image'First + 1 .. Image'Last)
                 else "");
      end Count_Image;

   begin
      case Item.Kind is
         when Process_Node =>
            if not Item.Made then
               return (if Node = Petal_Root then "petal, launching"
                       else "a process outside");
            elsif Item.Launched /= 0 then
               declare
                  Image : constant String :=
                    Natural'Image
                      (Natural'Max (Launched_Stage (Item.Launched), 1));
               begin
                  return Image (Image'First + 1 .. Image'Last) & " "
                    & Launched_Name (Item.Launched);
               end;
            elsif Item.Made_By /= 0 and then Item.Made_By /= Node then
               return "a process made by " & Label (Item.Made_By);
            else
               return "a process";
            end if;
         when Call_Node =>
            return Endpoint_Image (Item.Endpoint) & Count_Image;
         when Fault_Node =>
            return (if Item.Count > 1 then "page faults" else "page fault")
              & Count_Image;
      end case;
   end Label;

   --------------
   -- New_Node --
   --------------

   function New_Node (Item : Node_Record) return Natural is
   begin
      if Node_Count = Max_Nodes then
         Full := True;
         return 0;
      end if;
      Node_Count := Node_Count + 1;
      Nodes (Node_Count) := Item;
      return Node_Count;
   end New_Node;

   --------------
   -- Put_Node --
   --------------

   procedure Put_Node (Node : Positive; Depth : Natural) is
      Item     : Node_Record renames Nodes (Node);
      Children : Natural := 0;
      Child    : Natural := Item.First_Child;

      function Time (Cycles : Rose.Words.Word_64) return String
      is (Milliseconds_Image (Rose.Clock.Cycles_To_Nanoseconds (Cycles)));

   begin
      Ada_Text_IO.Put_Line
        ((1 .. 2 * Depth => ' ') & Label (Node) & ": " & Time (Item.Total)
         & ", " & Time (Item.Own) & " own");

      while Child /= 0 loop
         Children := Children + 1;
         Child := Nodes (Child).Next_Sibling;
      end loop;

      declare
         Order : array (1 .. Children) of Positive := (others => 1);
      begin
         Child := Item.First_Child;
         for I in Order'Range loop
            declare
               J : Natural := I - 1;
            begin
               while J > 0
                 and then Nodes (Order (J)).Total < Nodes (Child).Total
               loop
                  Order (J + 1) := Order (J);
                  J := J - 1;
               end loop;
               Order (J + 1) := Child;
            end;
            Child := Nodes (Child).Next_Sibling;
         end loop;

         for Next of Order loop
            Put_Node (Next, Depth + 1);
         end loop;
      end;
   end Put_Node;

   ------------
   -- Report --
   ------------

   procedure Report (Read_Cap : Rose.Capabilities.Capability) is
      Records : Natural := 0;
      Written : Natural := 0;
      Dropped : Natural := 0;
   begin
      Nodes := (others => <>);
      Node_Count := 0;
      Full := False;
      Slots := (others => <>);
      Petal_Root := 0;
      Next_Launch := 0;

      loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
            Copied : Natural;
         begin
            Rose.System_Calls.Initialize_Send (Params, Read_Cap);
            Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Records));
            Rose.System_Calls.Send_Buffer
              (Params, Buffer_Bytes, Buffer'Address, Writable => True);
            Rose.System_Calls.Receive_Words (Params, 3);
            Rose.System_Calls.Invoke_Capability (Params);
            exit when Params.Control.Flags (Rose.Invocation.Error)
              or else not Params.Control.Flags (Rose.Invocation.Send_Words);

            Copied := Natural (Params.Data (0));
            Written := Natural (Params.Data (1));
            Dropped := Natural (Params.Data (2));
            exit when Copied = 0 or else Copied > Buffer'Length;

            for Item of Buffer (1 .. Copied) loop
               Take (Item);
            end loop;

            Records := Records + Copied;
            exit when Records >= Written;
         end;
      end loop;

      --  A root's time is its own and its calls'.

      for Node of Nodes (1 .. Node_Count) loop
         if Node.Kind = Process_Node then
            Node.Total := Node.Own;
            declare
               Child : Natural := Node.First_Child;
            begin
               while Child /= 0 loop
                  Node.Total := Node.Total + Nodes (Child).Total;
                  Child := Nodes (Child).Next_Sibling;
               end loop;
            end;
         end if;
      end loop;

      --  The stages' processes first, in the pipeline's order, then the
      --  processes that they made, and petal's launching last.

      declare
         Last_Stage : Natural := 0;
      begin
         for Launch in 1 .. Launched_Count loop
            Last_Stage := Natural'Max (Last_Stage, Launched_Stage (Launch));
         end loop;

         for Stage in 0 .. Last_Stage loop
            for Node in 1 .. Node_Count loop
               if Nodes (Node).Kind = Process_Node
                 and then Nodes (Node).Launched /= 0
                 and then Launched_Stage (Nodes (Node).Launched) = Stage
               then
                  Put_Node (Node, 0);
               end if;
            end loop;
         end loop;
      end;

      for Node in 1 .. Node_Count loop
         if Nodes (Node).Kind = Process_Node
           and then Nodes (Node).Launched = 0
           and then Node /= Petal_Root
         then
            Put_Node (Node, 0);
         end if;
      end loop;

      if Petal_Root /= 0 then
         Put_Node (Petal_Root, 0);
      end if;

      declare
         Image : constant String := Natural'Image (Records);
      begin
         Ada_Text_IO.Put_Line
           ("profile:" & Image & " trace records");
      end;
      if Dropped > 0 then
         declare
            Image : constant String := Natural'Image (Dropped);
         begin
            Ada_Text_IO.Put_Line
              ("profile: the trace was full, and" & Image
               & " records were dropped: the tree is only the start");
         end;
      end if;
      if Full then
         Ada_Text_IO.Put_Line
           ("profile: the tree was full, and some calls are in their"
            & " callers' times");
      end if;
   end Report;

   ----------
   -- Take --
   ----------

   procedure Take (Item : Readings.Trace_Record) is
      Process : Slot_Record renames Slots (Item.Process mod 256);
   begin
      case Item.Kind is
         when Readings.Trace_Created =>
            declare
               Made_In : constant Natural :=
                 (if Item.Other = 0 then 0 else Context (Item.Other));
               Maker   : constant Natural :=
                 (if Made_In = 0 then 0 else Nodes (Made_In).Root);
               Root    : constant Natural :=
                 New_Node ((Kind => Process_Node, Count => 1, Made => True,
                            others => <>));
            begin
               Process := (Root => Root, others => <>);
               if Root /= 0 then
                  Nodes (Root).Root := Root;
                  if (Maker = 0 or else not Nodes (Maker).Made)
                    and then Next_Launch < Launched_Count
                  then
                     Next_Launch := Next_Launch + 1;
                     Nodes (Root).Launched := Next_Launch;
                  else
                     Nodes (Root).Made_By := Maker;
                  end if;
               end if;
            end;

         when Readings.Trace_Serve | Readings.Trace_Fault =>
            declare
               Kind   : constant Node_Kind :=
                 (if Item.Kind = Readings.Trace_Fault
                  or else Item.Value
                    = Rose.Words.Word_64
                        (Rose.Interfaces.Processes.Memory
                           .Page_Fault_Endpoint)
                  then Fault_Node else Call_Node);
               Parent : constant Natural := Context (Item.Other);
               Node   : Natural := 0;
            begin
               if Parent /= 0 then
                  Node := Nodes (Parent).First_Child;
                  while Node /= 0
                    and then (Nodes (Node).Kind /= Kind
                              or else Nodes (Node).Endpoint /= Item.Value)
                  loop
                     Node := Nodes (Node).Next_Sibling;
                  end loop;
                  if Node = 0 then
                     Node := New_Node
                       ((Kind => Kind, Endpoint => Item.Value,
                         others => <>));
                     if Node = 0 then
                        Node := Parent;
                     else
                        Add_Child (Parent, Node);
                     end if;
                  end if;
                  if Node /= Parent then
                     Nodes (Node).Count := Nodes (Node).Count + 1;
                  end if;
               end if;
               Process.Open := Node;
               Process.Started := Item.Counter;
            end;

         when Readings.Trace_End =>
            if Process.Open /= 0 then
               if Nodes (Process.Open).Kind /= Process_Node then
                  Nodes (Process.Open).Total :=
                    Nodes (Process.Open).Total
                    + (Item.Counter - Process.Started);
               end if;
               Process.Open := 0;
            end if;

         when Readings.Trace_Run =>
            declare
               Node : constant Natural := Context (Item.Process);
            begin
               if Node /= 0 then
                  Nodes (Node).Own := Nodes (Node).Own + Item.Value;
               end if;
            end;

         when others =>
            null;
      end case;
   end Take;

end Petal.Timing.Trees;
