with Ada.Strings.Unbounded;

with Rose.Objects;
with Rose.Version;
with Rose.Words;

with Rose.Interfaces.Objects;

with Http.Responses;

package body Serve_Status is

   use Ada.Strings.Unbounded;
   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;
   use type Rose.Words.Word_64;

   Ticks_Per_Second : constant := 100;
   --  The clock's tick is 10 ms.

   Page_Size : constant := 4_096;

   Max_Rows : constant := 200;
   --  The most processes the page lists.

   Receiving_Flag  : constant Rose.Words.Word := 4;
   Calling_Flag    : constant Rose.Words.Word := 8;
   Paging_Flag     : constant Rose.Words.Word := 16;
   --  Processes.Observer.Get_State's flags (Rose.Process_Readings).

   NL : constant Character := Character'Val (10);

   function Bytes_Image (Bytes : Rose.Words.Word_64) return String;
   --  Bytes in B, KiB or MiB, with one decimal for KiB and MiB.

   function CPU_Image (Ticks : Rose.Words.Word_64) return String;
   --  Ticks as seconds, with two decimals.

   function Image (Value : Rose.Words.Word_64) return String;
   --  Value in decimal, with no leading space.

   function Span_Image (Ticks : Rose.Words.Word_64) return String;
   --  Ticks as a span of time: days, if there are any, and then hours,
   --  minutes and seconds, as 3d 04:05:06.

   function State_Image
     (State : Rose.Words.Word;
      Flags : Rose.Words.Word)
      return String;
   --  The kernel's State, with the reason for a blocked process from its
   --  Flags, as ps names them.

   -----------------
   -- Bytes_Image --
   -----------------

   function Bytes_Image (Bytes : Rose.Words.Word_64) return String is

      function Tenths (Unit : Rose.Words.Word_64) return String;
      --  Bytes in Units, with one decimal.

      ------------
      -- Tenths --
      ------------

      function Tenths (Unit : Rose.Words.Word_64) return String is
         Scaled : constant Rose.Words.Word_64 := Bytes * 10 / Unit;
      begin
         return Image (Scaled / 10) & "." & Image (Scaled mod 10);
      end Tenths;

   begin
      if Bytes >= 1_048_576 then
         return Tenths (1_048_576) & " MiB";
      elsif Bytes >= 1_024 then
         return Tenths (1_024) & " KiB";
      else
         return Image (Bytes) & " B";
      end if;
   end Bytes_Image;

   ---------------
   -- CPU_Image --
   ---------------

   function CPU_Image (Ticks : Rose.Words.Word_64) return String is
      Hundredths : constant Rose.Words.Word_64 := Ticks mod 100;
   begin
      return Image (Ticks / Ticks_Per_Second) & "."
        & (if Hundredths < 10 then "0" else "") & Image (Hundredths)
        & " s";
   end CPU_Image;

   -----------
   -- Image --
   -----------

   function Image (Value : Rose.Words.Word_64) return String is
      Text : constant String := Rose.Words.Word_64'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ----------
   -- Page --
   ----------

   function Page
     (Statistics : in out Rose.Interfaces.Processes.System_Statistics
        .System_Statistics_Object'Class;
      Observer   : in out Rose.Interfaces.Processes.Observer
        .Observer_Object'Class)
      return String
   is
      Text : Unbounded_String;

      procedure Add (Line : String);
      --  Add Line, and a line feed.

      procedure Add_Process (Process : Rose.Objects.Object_Id);
      --  Add a row for Process. Raises Invocation_Error if it has ended.

      procedure Add_Columns;
      --  Add what the columns of the table of processes mean (#1842).

      procedure Add_Processes;
      --  Add the table of the processes that Observer sees.

      procedure Add_Total (Name : String; Value : String);
      --  Add a row of the table of totals.

      procedure Add_Totals;
      --  Add the table of totals. A total that can't be read is "-".

      ---------
      -- Add --
      ---------

      procedure Add (Line : String) is
      begin
         Append (Text, Line);
         Append (Text, NL);
      end Add;

      -----------------
      -- Add_Columns --
      -----------------

      procedure Add_Columns is

         procedure Column (Name, Meaning : String);
         --  Add the column Name, and what it means.

         ------------
         -- Column --
         ------------

         procedure Column (Name, Meaning : String) is
         begin
            Add ("<dt>" & Name & "</dt><dd>" & Meaning & "</dd>");
         end Column;

      begin
         Add ("<h3>What the columns mean</h3>");
         Add ("<dl>");
         Column ("Name", "The process's name.");
         Column ("State",
                 "What it is doing now: running; ready, waiting for the"
                 & " processor; receiving, waiting for a message; calling,"
                 & " waiting for a reply; paging, waiting for a page of"
                 & " its memory from storage; or starting, interrupted,"
                 & " faulted or killed.");
         Column ("CPU", "The processor time it has used.");
         Column ("Age", "How long ago it started.");
         Column ("Memory", "The memory it has in use now.");
         Column ("Calls", "The calls and messages it has sent.");
         Column ("Called",
                 "The calls and messages sent to it. The reply to a call "
                 & "that it waits on is not counted.");
         Add ("</dl>");
         Add ("<p>At most " & Image (Max_Rows) & " processes are listed.</p>");
      end Add_Columns;

      -----------------
      -- Add_Process --
      -----------------

      procedure Add_Process (Process : Rose.Objects.Object_Id) is
         Name : constant String := Observer.Process_Name (Process);
         State, Priority, Flags, Faults : Rose.Words.Word;
         CPU_Ticks, Age_Ticks           : Rose.Words.Word_64;
         Invocations, Received          : Rose.Words.Word_64;
         Resident, Reserved             : Rose.Words.Word_64;
      begin
         Observer.Get_State (Process, State, Priority, Flags, Faults);
         Observer.Get_Times (Process, CPU_Ticks, Age_Ticks);
         Observer.Get_Messages (Process, Invocations, Received);
         Observer.Get_Pages (Process, Resident, Reserved);

         Add ("<tr><td>" & Http.Responses.Escape (Name)
              & "</td><td>" & State_Image (State, Flags)
              & "</td><td class=""n"">" & CPU_Image (CPU_Ticks)
              & "</td><td class=""n"">" & Span_Image (Age_Ticks)
              & "</td><td class=""n"">" & Bytes_Image (Resident * Page_Size)
              & "</td><td class=""n"">" & Image (Invocations)
              & "</td><td class=""n"">" & Image (Received)
              & "</td></tr>");
      end Add_Process;

      -------------------
      -- Add_Processes --
      -------------------

      procedure Add_Processes is
         Process : Rose.Objects.Object_Id := 0;
         Rows    : Natural := 0;
      begin
         Add ("<table>");
         Add ("<tr><th>Name</th><th>State</th><th class=""n"">CPU</th>"
              & "<th class=""n"">Age</th><th class=""n"">Memory</th>"
              & "<th class=""n"">Calls</th><th class=""n"">Called</th>"
              & "</tr>");

         Process := Observer.Next_Process (0);
         while Process /= 0 and then Rows < Max_Rows loop

            --  A process that ends while it is read is left out: the
            --  observer refuses it as it does one that doesn't exist,
            --  and the next is still the one after its object id.

            begin
               Add_Process (Process);
               Rows := Rows + 1;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
            Process := Observer.Next_Process (Process);
         end loop;

         Add ("</table>");
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Add ("</table>");
            Add ("<p>The processes can't be read now.</p>");
      end Add_Processes;

      ---------------
      -- Add_Total --
      ---------------

      procedure Add_Total (Name : String; Value : String) is
      begin
         Add ("<tr><th>" & Name & "</th><td>" & Value & "</td></tr>");
      end Add_Total;

      ----------------
      -- Add_Totals --
      ----------------

      procedure Add_Totals is
         Ticks, Idle_Ticks            : Rose.Words.Word_64 := 0;
         Count, Ready, Limit          : Rose.Words.Word := 0;
         Total, Free, Dirty           : Rose.Words.Word_64 := 0;
         Stored, Regions              : Rose.Words.Word_64 := 0;
         Reads, Writes                : Rose.Words.Word_64 := 0;
         Have_Times, Have_Processes   : Boolean := True;
         Have_Memory, Have_Storage    : Boolean := True;
         Have_Transfers               : Boolean := True;
      begin
         begin
            Statistics.Get_Times (Ticks, Idle_Ticks);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Have_Times := False;
         end;
         begin
            Statistics.Get_Processes (Count, Ready, Limit);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Have_Processes := False;
         end;
         begin
            Statistics.Get_Memory (Total, Free, Dirty);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Have_Memory := False;
         end;
         begin
            Statistics.Get_Storage (Stored, Regions);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Have_Storage := False;
         end;
         begin
            Statistics.Get_Storage_Transfers (Reads, Writes);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Have_Transfers := False;
         end;

         Add ("<table>");
         Add_Total ("Up",
                    (if Have_Times then Span_Image (Ticks) else "-"));
         Add_Total ("Idle",
                    (if Have_Times and then Ticks > 0
                     then Image (Idle_Ticks * 100 / Ticks) & "%"
                     else "-"));
         Add_Total ("Processes",
                    (if Have_Processes
                     then Image (Rose.Words.Word_64 (Count))
                       & " (" & Image (Rose.Words.Word_64 (Ready))
                       & " ready, at most "
                       & Image (Rose.Words.Word_64 (Limit)) & ")"
                     else "-"));
         Add_Total ("Memory",
                    (if Have_Memory
                     then Bytes_Image (Total * Page_Size) & " ("
                       & Bytes_Image (Free * Page_Size) & " free, "
                       & Bytes_Image (Dirty * Page_Size)
                       & " written since the last checkpoint)"
                     else "-"));
         Add_Total ("Storage",
                    (if Have_Storage
                     then Bytes_Image (Stored * Page_Size) & " in "
                       & Image (Regions) & " regions"
                     else "-"));
         Add_Total ("Read and written",
                    (if Have_Transfers
                     then Bytes_Image (Reads * Page_Size) & " read, "
                       & Bytes_Image (Writes * Page_Size)
                       & " written since boot"
                     else "-"));
         Add ("</table>");
      end Add_Totals;

   begin
      Add ("<!DOCTYPE html>");
      Add ("<html lang=""en""><head><meta charset=""utf-8"">");
      Add ("<meta http-equiv=""refresh"" content="""
           & Image (Refresh_Seconds) & """>");
      Add ("<meta name=""viewport"""
           & " content=""width=device-width, initial-scale=1"">");
      Add ("<title>Rose: live status</title>");
      Add ("<link rel=""icon"" href=""favicon.svg"" "
           & "type=""image/svg+xml"">");
      Add ("<style>");
      Add ("body { font-family: sans-serif; max-width: 52em;"
           & " margin: 2em auto; padding: 0 1em; }");
      Add ("table { border-collapse: collapse; }");
      Add ("th, td { padding: 0.2em 0.8em; text-align: left;"
           & " vertical-align: top; }");
      Add (".n { text-align: right; font-variant-numeric: tabular-nums; }");
      Add ("tr:nth-child(even) td { background: #f2f2f2; }");
      Add ("dt { font-weight: bold; } dd { margin: 0 0 0.4em 1.5em; }");
      Add ("</style></head><body>");
      Add ("<h1>Rose: live status</h1>");
      Add ("<p>" & Http.Responses.Escape (Rose.Version.Full_Name)
           & ". Serve, a Rose program, builds this page each time it is"
           & " asked for, and it reloads every "
           & Image (Refresh_Seconds) & " seconds.</p>");
      Add ("<h2>System</h2>");
      Add_Totals;
      Add ("<h2>Processes</h2>");
      Add ("<p>The processes of the user that runs serve.</p>");
      Add_Processes;
      Add_Columns;
      Add ("<p><a href=""packages"">Installed packages</a> &middot; "
           & "<a href=""./"">Home</a></p>");
      Add ("</body></html>");
      return To_String (Text);
   end Page;

   ----------------
   -- Span_Image --
   ----------------

   function Span_Image (Ticks : Rose.Words.Word_64) return String is
      Seconds : constant Rose.Words.Word_64 := Ticks / Ticks_Per_Second;
      Days    : constant Rose.Words.Word_64 := Seconds / 86_400;

      function Two (Value : Rose.Words.Word_64) return String
      is ((if Value < 10 then "0" else "") & Image (Value));

      Clock : constant String :=
        Two (Seconds / 3_600 mod 24) & ":" & Two (Seconds / 60 mod 60)
        & ":" & Two (Seconds mod 60);
   begin
      return (if Days > 0 then Image (Days) & "d " else "") & Clock;
   end Span_Image;

   -----------------
   -- State_Image --
   -----------------

   function State_Image
     (State : Rose.Words.Word;
      Flags : Rose.Words.Word)
      return String
   is
   begin
      case State is
         when 1 =>
            return "starting";
         when 2 =>
            return "ready";
         when 3 =>
            return "running";
         when 4 =>
            if (Flags and Paging_Flag) /= 0 then
               return "paging";
            elsif (Flags and Calling_Flag) /= 0 then
               return "calling";
            elsif (Flags and Receiving_Flag) /= 0 then
               return "receiving";
            else
               return "blocked";
            end if;
         when 5 =>
            return "interrupted";
         when 6 =>
            return "faulted";
         when 7 =>
            return "killed";
         when others =>
            return "blocked";
      end case;
   end State_Image;

end Serve_Status;
