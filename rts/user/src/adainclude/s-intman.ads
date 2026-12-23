------------------------------------------------------------------------------
--                                                                          --
--                GNU ADA RUN-TIME LIBRARY (GNARL) COMPONENTS               --
--                                                                          --
--          S Y S T E M . I N T E R R U P T _ M A N A G E M E N T           --
--                                                                          --
--                                 S p e c                                  --
--                                                                          --
--         Copyright (C) 1992-2026, Free Software Foundation, Inc.          --
--                                                                          --
-- GNARL is free software; you can  redistribute it  and/or modify it under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  GNAT is distributed in the hope that it will be useful, but WITH- --
-- OUT ANY WARRANTY;  without even the  implied warranty of MERCHANTABILITY --
-- or FITNESS FOR A PARTICULAR PURPOSE.                                     --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation.               --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.                                          --
--                                                                          --
-- GNARL was developed by the GNARL team at Florida State University.       --
-- Extensive contributions were provided by Ada Core Technologies, Inc.     --
--                                                                          --
------------------------------------------------------------------------------

--  The Rose version (#363): a process's signals reach it as messages to
--  its signal endpoint (ADR 0006), not as interrupts of a thread, so the
--  tasking run-time system has no interrupts to manage, and an abort
--  wakes the task that it aborts (System.Task_Primitives.Operations).

with Interfaces.C;

package System.Interrupt_Management is
   pragma Preelaborate;

   type Interrupt_Mask is limited private;

   type Interrupt_ID is new Interfaces.C.int range 0 .. 31;

   type Interrupt_Set is array (Interrupt_ID) of Boolean;

   Abort_Task_Interrupt : constant Interrupt_ID := 0;
   --  No interrupt aborts a task

   Keep_Unmasked : Interrupt_Set := (others => False);
   Reserve       : Interrupt_Set := (others => False);

   procedure Initialize;
   --  Does nothing

private

   type Interrupt_Mask is null record;

end System.Interrupt_Management;
