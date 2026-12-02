with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Core.Pipe_Client;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Registry;

package body Tests.Pipe is

   use Ada.Streams;
   use Ada.Strings.Unbounded;

   package Reader_Clients renames
     Rose.Interfaces.Streams.Releasable_Reader.Client;

   package Writer_Clients renames
     Rose.Interfaces.Streams.Releasable_Writer.Client;

   Piece_Length : constant := 4096;
   --  The most one call carries: a user program's invoke buffer.

   Pieces : constant := 4;
   --  Enough pieces to fill the pipe (Pipe_Server.Capacity is 16 KiB).

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writer_Clients.Releasable_Writer_Client;
      Reader : in out Reader_Clients.Releasable_Reader_Client);
   --  Launch a pipe against Bank, and open its two sides.

   procedure Put
     (Writer : in out Writer_Clients.Releasable_Writer_Client;
      Text   : String);
   --  Write Text to the pipe.

   function Get
     (Reader : in out Reader_Clients.Releasable_Reader_Client;
      Size   : Stream_Element_Count)
      return String;
   --  One read, with a buffer of Size bytes: what it returned.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   ---------
   -- Get --
   ---------

   function Get
     (Reader : in out Reader_Clients.Releasable_Reader_Client;
      Size   : Stream_Element_Count)
      return String
   is
      Buffer : Stream_Element_Array (1 .. Size);
      Last   : Stream_Element_Offset;
   begin
      Reader.Read (Buffer, Last);
      declare
         Result : String (1 .. Natural (Last));
      begin
         for I in Result'Range loop
            Result (I) := Character'Val (Buffer (Stream_Element_Offset (I)));
         end loop;
         return Result;
      end;
   end Get;

   ---------------
   -- Open_Pipe --
   ---------------

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writer_Clients.Releasable_Writer_Client;
      Reader : in out Reader_Clients.Releasable_Reader_Client)
   is
      Program  : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
        Tests.Registry.Launcher ("pipe");
      Endpoint : constant Rose.Capabilities.Capability :=
        Program.Launch_Command (Bank);
      Input    : Rose.Capabilities.Capability;
      Output   : Rose.Capabilities.Capability;
   begin
      Rose.Core.Pipe_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Tests.Registry.Create_Endpoint,
         Input           => Input,
         Output          => Output);
      Writer.Open (Input);
      Reader.Open (Output);
   end Open_Pipe;

   ---------------
   -- Pipe_Test --
   ---------------

   function Pipe_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Pipe test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Pipe_Test;

   ---------
   -- Put --
   ---------

   procedure Put
     (Writer : in out Writer_Clients.Releasable_Writer_Client;
      Text   : String)
   is
      Bytes : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Bytes'Range loop
         Bytes (I) := Character'Pos (Text (Text'First + Natural (I) - 1));
      end loop;
      Writer.Write (Bytes);
   end Put;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Passed : Boolean := True;

      procedure Check
        (Name     : String;
         Got      : String;
         Expected : String);

      -----------
      -- Check --
      -----------

      procedure Check
        (Name     : String;
         Got      : String;
         Expected : String)
      is
      begin
         if Got /= Expected then
            Ada.Text_IO.Put (": " & Name & ": [" & Got & "]");
            Passed := False;
         end if;
      end Check;

   begin
      declare
         Writer : Writer_Clients.Releasable_Writer_Client;
         Reader : Reader_Clients.Releasable_Reader_Client;
      begin
         Open_Pipe (Bank, Writer, Reader);

         --  Two writes come out in order, as the reader asks for them.

         Put (Writer, "abc");
         Put (Writer, "defgh");
         Check ("a short read", Get (Reader, 4), "abcd");
         Check ("the rest", Get (Reader, 10), "efgh");

         --  Writes that fill the pipe exactly: none of them waits, since
         --  nothing else here could read.

         declare
            Long : String (1 .. Pieces * Piece_Length);
            Got  : Unbounded_String;
         begin
            for I in Long'Range loop
               Long (I) := Character'Val (Character'Pos ('a') + I mod 26);
            end loop;
            for P in 0 .. Pieces - 1 loop
               Put (Writer,
                    Long (P * Piece_Length + 1 .. (P + 1) * Piece_Length));
            end loop;
            while Length (Got) < Long'Length loop
               declare
                  Piece : constant String := Get (Reader, Piece_Length);
               begin
                  exit when Piece'Length = 0;
                  Append (Got, Piece);
               end;
            end loop;
            if To_String (Got) /= Long then
               Ada.Text_IO.Put
                 (": a full pipe: got" & Length (Got)'Image & " bytes");
               Passed := False;
            end if;
         end;

         --  Releasing the writer ends the stream once it is read, and
         --  every read after that returns nothing.

         Put (Writer, "end");
         Writer.Close;
         Check ("before the end", Get (Reader, 10), "end");
         Check ("the end", Get (Reader, 10), "");
         Check ("after the end", Get (Reader, 10), "");
         Reader.Close;
      end;

      --  Releasing the reader makes a write fail.

      declare
         Writer : Writer_Clients.Releasable_Writer_Client;
         Reader : Reader_Clients.Releasable_Reader_Client;
      begin
         Open_Pipe (Bank, Writer, Reader);
         Reader.Close;
         begin
            Put (Writer, "nobody reads this");
            Ada.Text_IO.Put (": a write to a closed pipe succeeded");
            Passed := False;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end;

      return Passed;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put (": a call failed");
         return False;
   end Run;

end Tests.Pipe;
