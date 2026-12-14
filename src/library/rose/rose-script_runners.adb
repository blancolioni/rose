with Ada.Streams;

package body Rose.Script_Runners is

   use Ada.Streams;

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;

   Chunk_Size : constant := 1024;
   --  What is read at once.

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   procedure Put
     (Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Text   : String);
   --  Write Text to Output.

   ---------
   -- Put --
   ---------

   procedure Put
     (Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Text   : String)
   is
      First : Positive := Text'First;
   begin
      while First <= Text'Last loop
         declare
            Last   : constant Natural :=
                       Natural'Min (First + Chunk_Size - 1, Text'Last);
            Buffer : Stream_Element_Array
                       (1 .. Stream_Element_Offset (Last - First + 1));
         begin
            for Index in First .. Last loop
               Buffer (Stream_Element_Offset (Index - First + 1)) :=
                 Character'Pos (Text (Index));
            end loop;
            Output.Write (Buffer);
            First := Last + 1;
         end;
      end loop;
   end Put;

   ---------
   -- Run --
   ---------

   function Run
     (Input       : in out
        Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Output      : in out
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Interpreter : in out
        Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
      Options     : Run_Options := (others => <>))
      return Run_Result
   is
      use all type Interpreters.Execute_Result;

      Result   : Run_Result;
      Line     : String (1 .. Max_Line_Length);
      Last     : Natural := 0;
      Too_Long : Boolean := False;
      In_Form  : Boolean := False;
      Over     : Boolean := False;
      Stopped  : Boolean := False;

      procedure End_Line;
      --  The line in Line (1 .. Last) is whole: run it.

      --------------
      -- End_Line --
      --------------

      procedure End_Line is
         Text_Last : Natural := Last;
      begin
         Result.Lines := Result.Lines + 1;

         if Too_Long then
            Result.Outcome := Line_Too_Long;
            Result.Line := Result.Lines;
            Stopped := True;
            return;
         end if;

         if Text_Last > 0 and then Line (Text_Last) = CR then
            Text_Last := Text_Last - 1;
         end if;

         if Options.Show_Prompts then
            Put (Output, Interpreter.Prompt & Line (1 .. Text_Last) & LF);
         end if;

         case Interpreter.Execute (Line (1 .. Text_Last), Output) is
            when Done =>
               In_Form := False;
            when More =>
               In_Form := True;
            when Failed =>
               In_Form := False;
               Result.Failures := Result.Failures + 1;
               if Result.First_Failure = 0 then
                  Result.First_Failure := Result.Lines;
               end if;
               if not Options.Keep_Going then
                  Result.Outcome := Line_Failed;
                  Result.Line := Result.Lines;
                  Stopped := True;
               end if;
            when Interrupted =>
               In_Form := False;
               Result.Outcome := Line_Interrupted;
               Result.Line := Result.Lines;
               Stopped := True;
            when Finished =>
               In_Form := False;
               Over := True;
               Stopped := True;
         end case;

         Last := 0;
      end End_Line;

      Buffer : Stream_Element_Array (1 .. Chunk_Size);
      Count  : Stream_Element_Offset;
   begin
      Read_Loop :
      loop
         Input.Read (Buffer, Count);
         exit Read_Loop when Count < Buffer'First;

         for Index in Buffer'First .. Count loop
            declare
               Ch : constant Character := Character'Val (Buffer (Index));
            begin
               if Ch = LF then
                  End_Line;
                  Too_Long := False;
                  exit Read_Loop when Stopped;
               elsif Last < Max_Line_Length then
                  Last := Last + 1;
                  Line (Last) := Ch;
               else
                  Too_Long := True;
               end if;
            end;
         end loop;
      end loop Read_Loop;

      --  A last line with no line feed after it.

      if not Stopped and then (Last > 0 or else Too_Long) then
         End_Line;
      end if;

      if Over then
         return Result;
      end if;

      if In_Form then
         Interpreter.Discard;
         if not Stopped then
            Result.Outcome := Unfinished_Form;
            Result.Line := Result.Lines;
         end if;
      end if;

      --  As at a terminal, the end of the input is End_Of_Input and then
      --  an empty line, which tells an interpreter that keeps a session
      --  to finish it.

      Interpreter.End_Of_Input;
      declare
         Ignored : constant Interpreters.Execute_Result :=
                     Interpreter.Execute ("", Output);
         pragma Unreferenced (Ignored);
      begin
         null;
      end;

      return Result;
   end Run;

end Rose.Script_Runners;
