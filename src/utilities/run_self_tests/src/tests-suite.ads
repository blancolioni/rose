with Tests.Ada_Calendar;
with Tests.Banks;
with Tests.Cap_Sets;
with Tests.Clock;
with Tests.Configuration;
with Tests.Containers;
with Tests.Contract;
with Tests.Direct;
with Tests.Directories;
with Tests.Dispatching;
with Tests.Exceptions;
with Tests.Files;
with Tests.Finalization;
with Tests.Float_Text;
with Tests.Heap;
with Tests.Interrupts;
with Tests.Kinds;
with Tests.Launch_Names;
with Tests.Library_Roles;
with Tests.Invalid_Caps;
with Tests.Memory;
with Tests.Numerics;
with Tests.Pausable;
with Tests.Processes;
with Tests.Records;
with Tests.Zip;
with Tests.Pipe;
with Tests.Task_Calls;
with Tests.Thread_Buffers;
with Tests.Regions;
with Tests.Network;
with Tests.Replacement;
with Tests.Reply_Caps;
with Tests.Rights;
with Tests.Screen;
with Tests.Secondary_Stack;
with Tests.Server;
with Tests.Shared_Regions;
with Tests.Shared_Segments;
with Tests.Signals;
with Tests.Signed;
with Tests.Smoke;
with Tests.Stack;
with Tests.Strings;
with Tests.Streams;
with Tests.Suspension;
with Tests.Text;
with Tests.Timers;
with Tests.Times;
with Tests.Unsaved_Memory;
with Tests.Users;
with Tests.Wide_Wide_Text;

package Tests.Suite is

   Test_Suite : constant array (Positive range <>) of Test_Function :=
                  (Tests.Smoke.Smoke_Test'Access,
                   Tests.Stack.Stack_Test'Access,
                   Tests.Secondary_Stack.Secondary_Stack_Test'Access,
                   Tests.Strings.String_Test'Access,
                   Tests.Server.Instance_Test'Access,
                   Tests.Heap.Heap_Test'Access,
                   Tests.Dispatching.Dispatching_Test'Access,
                   Tests.Exceptions.Exception_Test'Access,
                   Tests.Streams.Stream_Test'Access,
                   Tests.Containers.Container_Test'Access,
                   Tests.Finalization.Finalization_Test'Access,
                   Tests.Files.File_Test'Access,
                   Tests.Files.Writer_Test'Access,
                   Tests.Files.Untouched_Buffer_Test'Access,
                   Tests.Files.Cap_Stream_Test'Access,
                   Tests.Text.Lines_Test'Access,
                   Tests.Text.Line_Edit_Test'Access,
                   Tests.Processes.End_Process_Test'Access,
                   Tests.Processes.Bank_End_Test'Access,
                   Tests.Processes.Process_Limit_Test'Access,
                   Tests.Processes.Signal_Test'Access,
                   Tests.Interrupts.Interrupt_Test'Access,
                   Tests.Suspension.Suspend_Test'Access,
                   Tests.Suspension.Stop_Test'Access,
                   Tests.Pausable.Pausable_Test'Access,
                   Tests.Server.Endpoint_Limit_Test'Access,
                   Tests.Server.Offset_Buffer_Test'Access,
                   Tests.Server.Large_Buffer_Test'Access,
                   Tests.Directories.Directory_Test'Access,
                   Tests.Directories.Null_Directory_Test'Access,
                   Tests.Directories.Version_Test'Access,
                   Tests.Configuration.Configuration_Test'Access,
                   Tests.Times.Times_Test'Access,
                   Tests.Kinds.Kind_Test'Access,
                   Tests.Records.Records_Test'Access,
                   Tests.Zip.Zip_Test'Access,
                   Tests.Zip.Retype_Test'Access,
                   Tests.Zip.View_Test'Access,
                   Tests.Contract.Contract_Test'Access,
                   Tests.Pipe.Pipe_Test'Access,
                   Tests.Direct.Direct_Test'Access,
                   Tests.Users.User_Test'Access,
                   Tests.Users.Session_Test'Access,
                   Tests.Users.User_Layers_Test'Access,
                   Tests.Numerics.Numerics_Test'Access,
                   Tests.Numerics.Arrays_Test'Access,
                   Tests.Float_Text.Float_Text_Test'Access,
                   Tests.Wide_Wide_Text.Wide_Wide_Text_Test'Access,
                   Tests.Clock.Calendar_Test'Access,
                   Tests.Clock.Clock_Test'Access,
                   Tests.Timers.Timer_Test'Access,
                   Tests.Ada_Calendar.Ada_Calendar_Test'Access,
                   Tests.Numerics.Random_Seed_Test'Access,
                   Tests.Rights.Rights_Test'Access,
                   Tests.Launch_Names.Launch_Names_Test'Access,
                   Tests.Invalid_Caps.Invalid_Cap_Test'Access,
                   Tests.Invalid_Caps.No_Buffer_Test'Access,
                   Tests.Reply_Caps.Reply_Caps_Test'Access,
                   Tests.Memory.Copy_Test'Access,
                   Tests.Shared_Segments.Shared_Segment_Test'Access,
                   Tests.Shared_Segments.Overlap_Test'Access,
                   Tests.Shared_Regions.Shared_Regions_Test'Access,
                   Tests.Shared_Regions.Released_Region_Test'Access,
                   Tests.Unsaved_Memory.Unsaved_Memory_Test'Access,
                   Tests.Unsaved_Memory.Unsaved_Stack_Test'Access,
                   Tests.Regions.Put_Limit_Test'Access,
                   Tests.Regions.Reuse_Test'Access,
                   Tests.Screen.Screen_Test'Access,
                   Tests.Screen.Test_Surface_Test'Access,
                   Tests.Library_Roles.Library_Role_Test'Access,
                   Tests.Signals.Signal_Test'Access,
                   Tests.Banks.Dependent_Test'Access,
                   Tests.Banks.Reuse_Test'Access,
                   Tests.Banks.Release_Test'Access,
                   Tests.Banks.Limit_Test'Access,
                   Tests.Cap_Sets.Cap_Set_Test'Access,
                   Tests.Cap_Sets.Bank_Set_Test'Access,
                   Tests.Replacement.Deferral_Test'Access,
                   Tests.Replacement.Open_Calls_Test'Access,
                   Tests.Replacement.Replacement_Test'Access,
                   Tests.Replacement.Replace_Process_Test'Access,
                   Tests.Replacement.Replace_File_Test'Access,
                   Tests.Replacement.Replace_Directory_Test'Access,
                   Tests.Replacement.Replace_Auth_Test'Access,
                   Tests.Replacement.Replace_Kinds_Test'Access,
                   Tests.Replacement.Replace_User_Test'Access,
                   Tests.Network.Echo_Test'Access,
                   Tests.Network.Datagram_Test'Access,
                   Tests.Network.Connection_Test'Access,
                   Tests.Network.Resolver_Test'Access,
                   Tests.Network.Http_Test'Access,
                   Tests.Signed.Signed_Test'Access,

                   --  Last: once a second thread has run, every call is an
                   --  open call (ADR 0043), which tests that make their own
                   --  open calls, such as Open_Calls_Test, can't allow.

                   Tests.Task_Calls.Task_Call_Test'Access,
                   Tests.Thread_Buffers.Thread_Buffer_Test'Access);

end Tests.Suite;
