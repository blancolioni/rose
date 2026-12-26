package body Clock.Sync_Rules is

   use type Interfaces.Integer_64;
   use type Rose.Words.Word_64;

   -----------
   -- Check --
   -----------

   procedure Check
     (Current  : Rose.Words.Word_64;
      Offset   : Interfaces.Integer_64;
      Floor    : Rose.Words.Word_64;
      Trusted  : Boolean;
      Target   : out Rose.Words.Word_64;
      Accepted : out Boolean)
   is
   begin
      Target := Current;
      Accepted := False;

      if Offset >= 0 then
         declare
            Step : constant Rose.Words.Word_64 := Rose.Words.Word_64 (Offset);
         begin
            if Step > Rose.Words.Word_64'Last - Current
              or else Current + Step < Floor
            then
               return;
            end if;
            Target := Current + Step;
         end;
      else

         --  -(Offset + 1) + 1, so that Integer_64'First doesn't overflow.

         declare
            Back : constant Rose.Words.Word_64 :=
                     Rose.Words.Word_64 (-(Offset + 1)) + 1;
         begin
            if Back > Current
              or else Current - Back < Floor
              or else (Trusted and then Back > Max_Step_Back)
            then
               return;
            end if;
            Target := Current - Back;
         end;
      end if;

      Accepted := True;
   end Check;

end Clock.Sync_Rules;
