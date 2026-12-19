with Ada.Text_IO;

with Rose.Command_Line;
with Rose.Objects;

with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.Kinded_Directory.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Text.Lines;

procedure Rose.Core.Kind
  (Name      : String;
   Directory : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is
   use type Rose.Interfaces.Files.Directory.File_Kind;
   use type Rose.Objects.Endpoint_Id;

   Index : constant Natural := Directory.Find_Entry (Name);

   function File_Kind return String;
   --  The kind of the file at Index (ADR 0047, section 1), or "ordinary
   --  file" if Directory doesn't record kinds.

   function Hex_Image (Id : Rose.Objects.Endpoint_Id) return String;
   --  Id as 16#XXXX_XXXX_XXXX_XXXX#, as interfaces/endpoint-ids.txt
   --  writes it.

   ---------------
   -- File_Kind --
   ---------------

   function File_Kind return String is
      Kinded : Rose.Interfaces.Files.Kinded_Directory.Client
        .Kinded_Directory_Client;
      Kind   : Rose.Objects.Endpoint_Id;
   begin

      --  A directory gives Kinded_Directory as its Directory interface.
      --  The client isn't closed, which would delete the cap that
      --  Directory holds too.

      Kinded.Open (Directory.Directory_Cap);
      Kind := Kinded.Entry_Kind (Index);
      if Kind = Rose.Interfaces.Text.Lines.Lines_Interface
        or else Kind = Rose.Interfaces.Files.File.File_Interface
      then
         return "ordinary file";
      elsif Kind = Rose.Interfaces.Records.Sequence.Sequence_Interface then
         return "Records.Sequence";
      else
         return "kind " & Hex_Image (Kind);
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return "ordinary file";
   end File_Kind;

   ---------------
   -- Hex_Image --
   ---------------

   function Hex_Image (Id : Rose.Objects.Endpoint_Id) return String is
      Hex_Digits : constant String := "0123456789ABCDEF";
      Result     : String (1 .. 19) := (others => '_');
      Rest       : Rose.Objects.Endpoint_Id := Id;
   begin
      for I in reverse Result'Range loop
         if I mod 5 /= 0 then
            Result (I) := Hex_Digits (Natural (Rest mod 16) + 1);
            Rest := Rest / 16;
         end if;
      end loop;
      return "16#" & Result & "#";
   end Hex_Image;

begin
   if Index = 0 then
      raise Rose.Command_Line.Command_Failed
        with "there is no entry '" & Name & "'";
   end if;

   case Directory.Entry_File_Kind (Index) is
      when Rose.Interfaces.Files.Directory.Directory =>
         Ada.Text_IO.Put_Line (Name & ": directory");
      when Rose.Interfaces.Files.Directory.Special_File =>
         Ada.Text_IO.Put_Line (Name & ": special file");
      when Rose.Interfaces.Files.Directory.Ordinary_File =>
         Ada.Text_IO.Put_Line (Name & ": " & File_Kind);
   end case;
end Rose.Core.Kind;
