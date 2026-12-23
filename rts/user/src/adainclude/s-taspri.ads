------------------------------------------------------------------------------
--                                                                          --
--                GNU ADA RUN-TIME LIBRARY (GNARL) COMPONENTS               --
--                                                                          --
--               S Y S T E M . T A S K _ P R I M I T I V E S                --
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

--  The Rose version (#363): a task is a thread of Rose.Threads, and a lock
--  is a hold on switching (System.Task_Primitives.Operations), so a lock
--  keeps only its ceiling, and a task its thread and the stack that the
--  run-time system allocated for it.

with System.OS_Interface;
with System.OS_Locks;
pragma Unreferenced (System.OS_Locks);
--  System.Task_Primitives.Operations names it through this unit, as
--  GNAT's does.

package System.Task_Primitives is
   pragma Preelaborate;

   type Lock is limited private;
   --  Used for implementation of protected objects

   type Task_Body_Access is access procedure;
   --  Pointer to the task body's entry point (or possibly a wrapper
   --  declared local to the GNARL).

   type Private_Data is limited private;
   --  Any information that the GNULLI needs maintained on a per-task basis.
   --  A component of this type is guaranteed to be included in the
   --  Ada_Task_Control_Block.

   subtype Task_Address is System.Address;
   Task_Address_Size : constant := Standard'Address_Size;
   --  Type used for task addresses and its size

   Alternate_Stack_Size : constant := 0;
   --  No alternate signal stack is used on this platform

   type Suspension_Object is limited private;
   --  Used for Ada.Synchronous_Task_Control: GCC 15's System.Task_
   --  Primitives.Operations has its operations; GCC 16's doesn't use it.

private

   type Lock is record
      Ceiling : System.Any_Priority := System.Any_Priority'Last;
   end record;

   type Private_Data is limited record
      Thread : aliased System.OS_Interface.Thread_Id := 0;
      --  The task's thread, or 0 before it has one

      Stack : System.Address := System.Null_Address;
      --  The task's stack, which Create_Task allocated, or null
   end record;

   type Suspension_Object is limited record
      State   : Boolean := False;
      --  True once Set_True has come with no task waiting

      Waiting : Boolean := False;
      --  True while a task waits in Suspend_Until_True

      Waiter  : System.OS_Interface.Thread_Id := 0;
      --  The thread of the task that waits
   end record;

end System.Task_Primitives;
