--  Greet each argument, through the package Greetings, which HAC finds
--  beside this file (#1332).

with HAT;
with Greetings;

procedure Greet is
  use HAT;
begin
  if Argument_Count = 0 then
    Greetings.Hello (+"world");
  end if;
  for I in 1 .. Argument_Count loop
    Greetings.Hello (Argument (I));
  end loop;
end Greet;
