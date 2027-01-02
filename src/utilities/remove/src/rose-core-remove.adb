with Ada.Exceptions;

with Rose.Command_Line;

with Rose.Interfaces.Objects;

procedure Rose.Core.Remove
  (Target : in out Rose.Interfaces.Common.Removable.Removable_Object'Class)
is
begin

   --  Petal has resolved the word and refused one that names nothing to
   --  remove (ADR 0057, section 8), with the word in its message. What
   --  is left to fail is the removal itself, whose reason is short
   --  (#2184): the command no longer has the word to name.

   Target.Remove;
exception
   when E : Rose.Interfaces.Objects.Invocation_Error =>
      declare
         Text : constant String := Ada.Exceptions.Exception_Message (E);
      begin
         for I in Text'First .. Text'Last - 1 loop
            if Text (I .. I + 1) = ": " then
               raise Rose.Command_Line.Command_Failed
                 with "cannot remove it" & Text (I .. Text'Last);
            end if;
         end loop;
         raise Rose.Command_Line.Command_Failed with "cannot remove it";
      end;
end Rose.Core.Remove;
