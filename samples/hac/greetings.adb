package body Greetings is

  procedure Hello (Name : HAT.VString) is
    use HAT;
  begin
    Put_Line ("Hello, " & Name & ", from HAC on Rose");
  end Hello;

end Greetings;
