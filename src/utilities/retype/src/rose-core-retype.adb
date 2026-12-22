with Rose.Command_Line;
with Rose.Kind_Names;
with Rose.Objects;

with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Objects;

procedure Rose.Core.Retype
  (Name      : String;
   Kind      : String;
   Directory : in out
     Rose.Interfaces.Files.Rekinding_Directory
       .Rekinding_Directory_Object'Class)
is
   use type Rose.Interfaces.Files.Directory.File_Kind;
   use type Rose.Objects.Endpoint_Id;

   New_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Kind_Names.Kind_Of (Kind);

   procedure Fail (Reason : String)
     with No_Return;
   --  Fail the launch call with a message that says that the file's kind
   --  can't be changed, and why.

   ----------
   -- Fail --
   ----------

   procedure Fail (Reason : String) is
   begin
      raise Rose.Command_Line.Command_Failed
        with "cannot make '" & Name & "' " & Kind & Reason;
   end Fail;

   Index : Natural;

begin
   if New_Kind = 0 then
      raise Rose.Command_Line.Command_Failed
        with "there is no kind called '" & Kind & "'";
   end if;

   Index := Directory.Find_Entry (Name);
   if Index = 0 then
      raise Rose.Command_Line.Command_Failed
        with "there is no entry '" & Name & "'";
   elsif Directory.Entry_File_Kind (Index)
     /= Rose.Interfaces.Files.Directory.Ordinary_File
   then
      Fail (": it isn't an ordinary file");
   end if;

   begin
      Directory.Change_Kind (Name, New_Kind);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Fail ("");
   end;
end Rose.Core.Retype;
