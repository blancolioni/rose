--  Root package for Log server

with Rose.Capabilities;
with Rose.Checkpoints;
with Rose.Words;

package Log is

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 1;
   Get_Cap_From_Set    : constant Rose.Capabilities.Capability := 2;

   Console_Cap         : Rose.Capabilities.Capability;
   Start_Log_Cap       : Rose.Capabilities.Capability;
   Store_Committed_Cap : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   --  The store's Storage_Checkpoint.Committed, which is called after
   --  each entry is committed (ADR 0038, section 6).

   Mem_Committed_Cap   : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   --  The memory server's Log_Committed, which is sent to without
   --  waiting after each entry is committed (#952).

   Log_Page_Size : constant := 2 ** 12;
   Log_Page_Bits : constant := Log_Page_Size * 8;

   Log_Version        : constant Rose.Words.Word_32 :=
                          Rose.Checkpoints.Log_Format_Version;
   Oldest_Log_Version : constant Rose.Words.Word_32 :=
                          Rose.Checkpoints.Oldest_Log_Format_Version;
   --  Version 2 added the generation to the log and entry headers, and
   --  version 3 the sequence number to the entry header, so that the
   --  log can wrap around (#951). Version 4 divides the log into segments
   --  (ADR 0064), and a log of an earlier version is not read: the
   --  system is installed again. Version 5 adds an entry's table map
   --  (ADR 0064, section 10). The log server reads entries and roots of
   --  versions 4 and 5, and writes version 5: 0.6 reads the log that 0.5
   --  wrote (ADR 0031, section 7).
   type Log_Location_Id is new Rose.Words.Word_64;

end Log;
