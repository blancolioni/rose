with Rose.Interfaces.Processes.Observer;
with Rose.Interfaces.Processes.System_Statistics;

package Serve_Status is

   --  The page that serve builds for /status (#1441): the whole system's
   --  totals, which are public (ADR 0054, section 5), and the processes
   --  that an observer sees, which for serve is the observer of its
   --  user's bank (section 2). Never the system observer: the page is
   --  for anyone who asks.

   Refresh_Seconds : constant := 10;
   --  How often the page asks to be loaded again.

   function Page
     (Statistics : in out Rose.Interfaces.Processes.System_Statistics
        .System_Statistics_Object'Class;
      Observer   : in out Rose.Interfaces.Processes.Observer
        .Observer_Object'Class)
      return String;
   --  The page, as HTML, read from Statistics and Observer now. Its only
   --  link is relative, so that it works under any path that a proxy
   --  puts it at. A total that can't be read is shown as "-", and a
   --  process that ends while it is read is left out.

end Serve_Status;
