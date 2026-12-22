with System;
with Rose.Boot.Console;
with Rose.Addresses;

package body Rose.Kernel.Processes.Debug is

   procedure Put_Entry (Pid : Process_Id);
   --  Put Pid, which names an entry of the process table.

   ---------
   -- Put --
   ---------

   procedure Put (Pid : Process_Id) is
   begin
      if not Has_Entry (Pid) then
         Rose.Boot.Console.Put (Natural (Pid));
         Rose.Boot.Console.Put ("/none");
         return;
      end if;

      Put_Entry (Pid);
   end Put;

   ---------------
   -- Put_Entry --
   ---------------

   procedure Put_Entry (Pid : Process_Id) is
      Name : String renames Entry_Of (Pid).Name;
   begin
      Rose.Boot.Console.Put (Natural (Pid));
      if Name (Name'First) /= '/' then
         Rose.Boot.Console.Put ("/");
      end if;
      for Ch of Name loop
         if Ch = ' ' then  --  exit when triggers an infinite loop warning
            exit;          --  on gcc 8.2.1
         end if;
         Rose.Boot.Console.Put (Ch);
      end loop;
      Rose.Boot.Console.Put ("[");
      if Is_Blocked_On_Reply (Pid) then
         Rose.Boot.Console.Put ("BR");
      else
         Rose.Boot.Console.Put
           (case Entry_Of (Pid).State is
               when Available   => "A",
               when Starting    => "S",
               when Ready       => "R",
               when Running     => "X",
               when Blocked     => "B",
               when Interrupted => "I",
               when Faulted     => "F",
               when Killed      => "K");
      end if;

      Rose.Boot.Console.Put ("]");
   end Put_Entry;

   -----------------------------
   -- Put_Instruction_Pointer --
   -----------------------------

   procedure Put_Instruction_Pointer (Pid : Process_Id) is
   begin
      Rose.Boot.Console.Put
        (Rose.Kernel.Arch.Instruction_Pointer (Entry_Of (Pid).Stack));
   end Put_Instruction_Pointer;

   --------------------
   -- Report_Process --
   --------------------

   procedure Report_Process
     (Pid : Rose.Kernel.Processes.Process_Id;
      Show_Stack : Boolean := False)
   is
      use Rose.Boot.Console;
      use Rose.Words;
      Proc : Kernel_Process_Entry renames
               Entry_Of (Pid).all;
   begin
      Put ("Name:   ");
      Put (Proc.Name);
      Put ("     pid ");
      Put (Pid);
      New_Line;
      Rose.Kernel.Arch.Put_Registers (Proc.Stack);
      if Show_Stack then
         declare
            --  A process's stack is in the low 4 GB on both
            --  architectures (ADR 0069), so it is shown in 32-bit words.
            ESP        : constant Word_32 :=
                           Word_32
                             (Rose.Kernel.Arch.Stack_Pointer (Proc.Stack));
            X          : Word_32 := ESP - ESP mod 16;
            Start_Line : Boolean := True;
            Line_Count : Natural := 0;
         begin
            while X < Process_Stack_Bound and then Line_Count < 32 loop
               if Start_Line then
                  Put (X);
                  Put (": ");
                  Start_Line := False;
               end if;

               Put (" ");

               if X >= ESP then
                  declare
                     A : constant System.Address :=
                           Rose.Addresses.To_System_Address
                             (Rose.Addresses.Virtual_Address (X));
                     Y : Word_32;
                     pragma Import (Ada, Y);
                     for Y'Address use A;
                  begin
                     Put (Y);
                  end;
               else
                  Put ("         ");
               end if;
               X := X + 4;
               if X mod 16 = 0 then
                  New_Line;
                  Start_Line := True;
                  Line_Count := Line_Count + 1;
               end if;
            end loop;

            if X mod 16 /= 0 then
               New_Line;
            end if;
         end;
      end if;
   end Report_Process;

end Rose.Kernel.Processes.Debug;
