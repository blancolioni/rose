with Ada.Strings.Unbounded;

with Rose.Capabilities.Standard;
with Rose.Command_Line.Launch;
with Rose.Command_Signatures;
with Rose.System_Calls;

with Rose.Core.Holds_Metadata;

with Rose.Interfaces.Core.Processes;

procedure Rose.Core.Holds
  (Standard_Output : in out
     Rose.Core.Holds_Streams.Standard_Output.Writer)
is
   use type Rose.Capabilities.Capability;

   package Launch renames Rose.Command_Line.Launch;
   package Processes renames Rose.Interfaces.Core.Processes;
   package Signatures renames Rose.Command_Signatures;

   Max_Slots : constant := 1024;
   --  The most caps that holds lists. It holds a few dozen.

   type Slot_Array is
     array (1 .. Max_Slots) of Rose.Capabilities.Capability;

   Slots      : Slot_Array := (others => Rose.Capabilities.Null_Capability);
   Slot_Count : Natural := 0;
   --  The slots in use, read before any record is written, since writing
   --  can make caps of its own.

   Signature : Signatures.Signature;
   --  Holds's own declaration, from the metadata that the IDL compiler
   --  put in its executable (ADR 0002).

   function Interface_Of (Name : String) return String;
   --  The interface that the declaration gives the role member or the
   --  argument Name, or "" if it gives none.

   procedure Put
     (Slot           : Rose.Capabilities.Capability;
      Origin         : Processes.Cap_Origin;
      Name           : String := "";
      Interface_Name : String := "");
   --  Write the record of the cap in Slot.

   procedure Put_Slot (Slot : Rose.Capabilities.Capability);
   --  Write the record of the cap in Slot, from what holds was told it
   --  is.

   ------------------
   -- Interface_Of --
   ------------------

   function Interface_Of (Name : String) return String is
      function Text (Field : Signatures.Slice) return String
      is (Signatures.Value (Signature, Field));
   begin
      for I in 1 .. Signature.Argument_Count loop
         declare
            Argument : Signatures.Argument_Record renames
              Signature.Arguments (I);
         begin
            if Text (Argument.Name) = Name then
               return (if Argument.Of_Type in Signatures.Interface_Type
                       then Text (Argument.Interface_Name)
                       else "");
            end if;
         end;
      end loop;

      for M in 1 .. Signature.Member_Count loop
         if Text (Signature.Members (M).Name) = Name then
            declare
               Index : constant Natural := Signature.Members (M).Cap_Index;
            begin
               for S in 1 .. Signature.Stream_Count loop
                  if Signature.Streams (S).Cap_Index = Index then
                     return (if Signature.Streams (S).Kind
                             in Signatures.Input_Stream
                             then "Streams.Reader"
                             else "Streams.Writer");
                  end if;
               end loop;

               for R in 1 .. Signature.Role_Cap_Count loop
                  if Signature.Role_Caps (R).Cap_Index = Index then
                     return Text (Signature.Role_Caps (R).Interface_Name);
                  end if;
               end loop;
            end;
         end if;
      end loop;

      return "";
   end Interface_Of;

   ---------
   -- Put --
   ---------

   procedure Put
     (Slot           : Rose.Capabilities.Capability;
      Origin         : Processes.Cap_Origin;
      Name           : String := "";
      Interface_Name : String := "")
   is
   begin
      Standard_Output.Put
        (Processes.Held_Cap'
           (Slot           => Natural (Slot),
            Origin         => Origin,
            Name           =>
              Ada.Strings.Unbounded.To_Unbounded_String (Name),
            Interface_Name =>
              Ada.Strings.Unbounded.To_Unbounded_String (Interface_Name)));
   end Put;

   --------------
   -- Put_Slot --
   --------------

   procedure Put_Slot (Slot : Rose.Capabilities.Capability) is
   begin
      if Slot = Rose.Capabilities.Standard.Process_Interface_Cap then
         Put (Slot, Processes.Process_Interface);
         return;
      elsif Slot = Rose.Capabilities.Standard.Command_Endpoint_Cap then
         Put (Slot, Processes.Command_Endpoint);
         return;
      elsif Slot = Launch.Launch_Reply_Cap then
         Put (Slot, Processes.Launch_Reply);
         return;
      end if;

      for I in 1 .. Launch.Declared_Count loop
         if Launch.Declared_Cap (I) = Slot then
            declare
               Name : constant String := Launch.Declared_Name (I);
            begin
               Put (Slot, Processes.Declared, Name, Interface_Of (Name));
               return;
            end;
         end if;
      end loop;

      Put (Slot, Processes.Run_Time);
   end Put_Slot;

begin
   Signatures.Parse (Rose.Core.Holds_Metadata.Text, Signature);

   declare
      Slot : Rose.Capabilities.Capability :=
               Rose.System_Calls.Next_Slot
                 (Rose.Capabilities.Null_Capability);
   begin
      while Slot /= Rose.Capabilities.Null_Capability
        and then Slot_Count < Max_Slots
      loop
         Slot_Count := Slot_Count + 1;
         Slots (Slot_Count) := Slot;
         Slot := Rose.System_Calls.Next_Slot (Slot);
      end loop;
   end;

   for I in 1 .. Slot_Count loop
      Put_Slot (Slots (I));
   end loop;
end Rose.Core.Holds;
