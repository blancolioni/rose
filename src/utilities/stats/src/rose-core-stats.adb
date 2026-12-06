with Rose.Words;

with Rose.Interfaces.Core.Statistics;
with Rose.Interfaces.Core.Units;

procedure Rose.Core.Stats
  (Standard_Output           : in out
     Rose.Core.Stats_Streams.Standard_Output.Writer;
   System_Statistics_Service : in out
     Rose.Interfaces.Processes.System_Statistics
       .System_Statistics_Object'Class)
is
   use type Rose.Words.Word_64;
   use type Rose.Interfaces.Core.Units.Duration;

   Tick      : constant Rose.Interfaces.Core.Units.Duration := 10_000_000;
   --  The clock's tick, 10 ms, in nanoseconds.

   Page_Size : constant Rose.Words.Word_64 := 4096;

   function Bytes
     (Pages : Rose.Words.Word_64)
      return Rose.Interfaces.Core.Units.Bytes
   is (Rose.Interfaces.Core.Units.Bytes (Pages * Page_Size));

   function Time
     (Ticks : Rose.Words.Word_64)
      return Rose.Interfaces.Core.Units.Duration
   is (Rose.Interfaces.Core.Units.Duration (Ticks) * Tick);

   Ticks, Idle_Ticks   : Rose.Words.Word_64;
   Count, Ready, Limit : Rose.Words.Word;
   Total, Free, Dirty  : Rose.Words.Word_64;
   Pages, Regions      : Rose.Words.Word_64;
   Reads, Writes       : Rose.Words.Word_64;

begin
   System_Statistics_Service.Get_Times (Ticks, Idle_Ticks);
   System_Statistics_Service.Get_Processes (Count, Ready, Limit);
   System_Statistics_Service.Get_Memory (Total, Free, Dirty);
   System_Statistics_Service.Get_Storage (Pages, Regions);
   System_Statistics_Service.Get_Storage_Transfers (Reads, Writes);

   Standard_Output.Put
     (Rose.Interfaces.Core.Statistics.Totals'
        (Up            => Time (Ticks),
         Idle          => Time (Idle_Ticks),
         Processes     => Natural (Count),
         Ready         => Natural (Ready),
         Process_Limit => Natural (Limit),
         Memory        => Bytes (Total),
         Free_Memory   => Bytes (Free),
         Dirty_Memory  => Bytes (Dirty),
         Stored        => Bytes (Pages),
         Regions       => Natural (Regions),
         Read          => Bytes (Reads),
         Written       => Bytes (Writes)));
end Rose.Core.Stats;
