with Ada.Strings.Unbounded;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Endpoint_Names;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Core.Processes;
with Rose.Interfaces.Objects;

procedure Rose.Core.Inspect
  (Standard_Output          : in out
     Rose.Core.Inspect_Streams.Standard_Output.Writer;
   Session_Observer_Service : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   User_Observer_Service    : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   System_Observer_Service  : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   Process                  : String;
   User                     : Boolean := False)
is
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;
   use type Rose.Words.Word_64;

   package Processes renames Rose.Interfaces.Core.Processes;

   Read_Flag       : constant Rose.Words.Word := 1;
   Write_Flag      : constant Rose.Words.Word := 2;
   Execute_Flag    : constant Rose.Words.Word := 4;
   Single_Use_Flag : constant Rose.Words.Word := 8;
   Valid_Flag      : constant Rose.Words.Word := 16;
   --  Processes.Observer.Get_Cap's flags (Rose.Cap_Readings).

   function Has
     (Flags : Rose.Words.Word;
      Flag  : Rose.Words.Word)
      return Boolean
   is ((Flags and Flag) /= 0);

   function Is_Object_Id (Text : String) return Boolean
   is (Text'Length in 1 .. 19
       and then (for all Ch of Text => Ch in '0' .. '9'));
   --  True if Text is a number, which is taken as an object id. Nineteen
   --  digits are always less than 2 ** 64.

   function Kind_Of (Kind : Rose.Words.Word) return Processes.Cap_Kind;
   --  The record's kind for the kernel's Kind.

   procedure Inspect
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class);
   --  Write a record for each cap of each process that Process names
   --  which Observer sees. Fails if there is none.

   function Object_Id_Of (Text : String) return Rose.Objects.Object_Id
     with Pre => Is_Object_Id (Text);
   --  The object id that Text gives in decimal.

   procedure Put_Cap
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Target   : Rose.Objects.Object_Id;
      Name     : String;
      Slot     : Rose.Words.Word);
   --  Write the record of the cap in Target's Slot. Raises
   --  Invocation_Error if Target no longer holds a cap there.

   procedure Put_Process
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Target   : Rose.Objects.Object_Id;
      Name     : String);
   --  Write a record for each cap that Target, whose name is Name, holds.
   --  A cap that goes while it is read is left out. Raises
   --  Invocation_Error if Target ends.

   -------------
   -- Inspect --
   -------------

   procedure Inspect
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class)
   is
      Found : Boolean := False;
   begin
      if Is_Object_Id (Process) then
         declare
            Target : constant Rose.Objects.Object_Id :=
                       Object_Id_Of (Process);
         begin
            Put_Process (Observer, Target, Observer.Process_Name (Target));
            Found := True;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      else
         declare
            Target : Rose.Objects.Object_Id := Observer.Next_Process (0);
         begin
            while Target /= 0 loop

               --  As in ps, a process that ends while inspect reads it is
               --  left out, and the next is still the one after its
               --  object id.

               begin
                  if Observer.Process_Name (Target) = Process then
                     Found := True;
                     Put_Process (Observer, Target, Process);
                  end if;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;
               Target := Observer.Next_Process (Target);
            end loop;
         end;
      end if;

      if not Found then
         raise Rose.Command_Line.Command_Failed
           with "no process '" & Process & "' that inspect can see";
      end if;
   end Inspect;

   -------------
   -- Kind_Of --
   -------------

   function Kind_Of (Kind : Rose.Words.Word) return Processes.Cap_Kind is
   begin
      case Kind is
         when 1 =>
            return Processes.Page_Object;
         when 2 =>
            return Processes.Meta;
         when 3 =>
            return Processes.Process;
         when 4 =>
            return Processes.Endpoint;
         when 5 =>
            return Processes.Receive;
         when 6 =>
            return Processes.Interrupt;
         when 7 =>
            return Processes.Kernel;
         when 8 =>
            return Processes.Boot;
         when 9 =>
            return Processes.Copy;
         when 10 =>
            return Processes.Physical_Memory;
         when 12 =>
            return Processes.Page_Table;
         when 13 =>
            return Processes.Reply;
         when 14 =>
            return Processes.Architecture;
         when others =>
            return Processes.Other;
      end case;
   end Kind_Of;

   ------------------
   -- Object_Id_Of --
   ------------------

   function Object_Id_Of (Text : String) return Rose.Objects.Object_Id is
      Result : Rose.Objects.Object_Id := 0;
   begin
      for Ch of Text loop
         Result := Result * 10
           + Rose.Objects.Object_Id
               (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      return Result;
   end Object_Id_Of;

   -------------
   -- Put_Cap --
   -------------

   procedure Put_Cap
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Target   : Rose.Objects.Object_Id;
      Name     : String;
      Slot     : Rose.Words.Word)
   is
      Kind, Flags, Index : Rose.Words.Word;
      Endpoint           : Rose.Words.Word_64;
      Server             : Rose.Objects.Object_Id;
      Identifier         : Rose.Words.Word;
   begin
      Observer.Get_Cap (Target, Slot, Kind, Flags, Index, Endpoint);
      Observer.Get_Cap_Server (Target, Slot, Server, Identifier);

      declare
         function Server_Name return String;

         -----------------
         -- Server_Name --
         -----------------

         function Server_Name return String is
         begin
            if Server = 0 then
               return "";
            else
               return Observer.Process_Name (Server);
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               return "";
         end Server_Name;

      begin
         Standard_Output.Put
           (Processes.Cap_Info'
              (Process      => Rose.Words.Word_64 (Target),
               Process_Name =>
                 Ada.Strings.Unbounded.To_Unbounded_String (Name),
               Slot         => Natural (Slot),
               Kind         => Kind_Of (Kind),
               Read         => Has (Flags, Read_Flag),
               Write        => Has (Flags, Write_Flag),
               Execute      => Has (Flags, Execute_Flag),
               Single_Use   => Has (Flags, Single_Use_Flag),
               Valid        => Has (Flags, Valid_Flag),
               Index        => Natural (Index),
               Endpoint     => Endpoint,
               Operation    =>
                 Ada.Strings.Unbounded.To_Unbounded_String
                   (if Endpoint = 0 then ""
                    else Rose.Endpoint_Names.Name (Endpoint)),
               Server       => Rose.Words.Word_64 (Server),
               Server_Name  =>
                 Ada.Strings.Unbounded.To_Unbounded_String (Server_Name),
               Identifier   => Rose.Words.Word_64 (Identifier)));
      end;
   end Put_Cap;

   -----------------
   -- Put_Process --
   -----------------

   procedure Put_Process
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Target   : Rose.Objects.Object_Id;
      Name     : String)
   is
      Slot : Rose.Words.Word := Observer.Next_Cap (Target, 0);
   begin
      while Slot /= 0 loop

         --  A cap that is deleted between Next_Cap and Get_Cap is refused
         --  as a slot that was always empty, and is left out. If the
         --  process has ended, Next_Cap fails too.

         begin
            Put_Cap (Observer, Target, Name, Slot);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Slot := Observer.Next_Cap (Target, Slot);
      end loop;
   end Put_Process;

begin

   --  The observers are chosen as ps chooses them (ADR 0054, section 2):
   --  the system observer under "sudo observe", which petal gives only
   --  then, and the null cap otherwise (ADR 0021, section 3); the user's
   --  with -u; and the session's by default.

   if System_Observer_Service.Observer_Cap
     /= Rose.Capabilities.Null_Capability
   then
      Inspect (System_Observer_Service);
   elsif User then
      Inspect (User_Observer_Service);
   else
      Inspect (Session_Observer_Service);
   end if;
end Rose.Core.Inspect;
