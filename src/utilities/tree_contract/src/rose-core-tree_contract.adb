with Ada.Text_IO;

with Tree_Contract;

procedure Rose.Core.Tree_Contract
  (Directory : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is
begin
   Ada.Text_IO.Put ("tree contract");

   if Standard.Tree_Contract.Check (Directory.Directory_Cap, "tree") then
      Ada.Text_IO.Put_Line (": passed");
   else
      Ada.Text_IO.New_Line;
      raise Program_Error with "tree contract failed";
   end if;
end Rose.Core.Tree_Contract;
