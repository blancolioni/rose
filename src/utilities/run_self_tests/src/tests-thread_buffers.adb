with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Core.Pipe_Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Registry;

package body Tests.Thread_Buffers is

   use Ada.Streams;

   package Readers renames Rose.Interfaces.Streams.Releasable_Reader.Client;
   package Writers renames Rose.Interfaces.Streams.Releasable_Writer.Client;

   Piece_Bytes : constant := 200;
   --  What each write carries: small, so that there are many writes.

   Pieces : constant := 320;

   Total_Bytes : constant := Pieces * Piece_Bytes;

   Read_Bytes : constant := 1024;
   --  The most that one read asks for.

   Time_Limit : constant Duration := 30.0;

   function Expected
     (Position : Stream_Element_Offset)
      return Stream_Element
   is (Stream_Element (Position mod 251 + 1));
   --  The byte at Position, from 0, of the stream: never zero, and its
   --  period isn't a multiple of a piece, so a piece out of place shows.

   Pipe_Reader : Readers.Releasable_Reader_Client;
   --  The pipe's reader, which the task reads.

   --  What the task found, which the main task reads once Finished is
   --  set.

   Received     : Stream_Element_Offset := 0;
   Bad_Position : Stream_Element_Offset := -1;
   Bad_Value    : Stream_Element := 0;
   Failure      : Boolean := False;

   protected Finished is
      procedure Set;
      entry Wait;
   private
      Done : Boolean := False;
   end Finished;

   task type Reader_Task
     with Storage_Size => 32 * 1024;
   --  Read Pipe_Reader until the stream ends, and check every byte.

   type Reader_Access is access Reader_Task;

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writers.Releasable_Writer_Client;
      Reader : in out Readers.Releasable_Reader_Client);
   --  Launch a pipe against Bank, and open its two ends.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its pipe in Bank.

   --------------
   -- Finished --
   --------------

   protected body Finished is

      ---------
      -- Set --
      ---------

      procedure Set is
      begin
         Done := True;
      end Set;

      ----------
      -- Wait --
      ----------

      entry Wait when Done is
      begin
         Done := False;
      end Wait;

   end Finished;

   ---------------
   -- Open_Pipe --
   ---------------

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writers.Releasable_Writer_Client;
      Reader : in out Readers.Releasable_Reader_Client)
   is
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Tests.Registry.Launcher ("pipe").all;
      Input   : Rose.Capabilities.Capability;
      Output  : Rose.Capabilities.Capability;
   begin
      Rose.Core.Pipe_Client.Call
        (Endpoint        => Program.Launch_Command (Bank),
         Create_Endpoint => Tests.Registry.Create_Endpoint,
         Input           => Input,
         Output          => Output);
      Writer.Open (Input);
      Reader.Open (Output);
   end Open_Pipe;

   -----------------
   -- Reader_Task --
   -----------------

   task body Reader_Task is
      Buffer   : Stream_Element_Array (1 .. Read_Bytes);
      Last     : Stream_Element_Offset;
      Position : Stream_Element_Offset := 0;
   begin
      loop
         Pipe_Reader.Read (Buffer, Last);
         exit when Last < Buffer'First;
         for I in Buffer'First .. Last loop
            if Buffer (I) /= Expected (Position)
              and then Bad_Position < 0
            then
               Bad_Position := Position;
               Bad_Value := Buffer (I);
            end if;
            Position := Position + 1;
         end loop;
      end loop;
      Received := Position;
      Finished.Set;
   exception
      when others =>
         Received := Position;
         Failure := True;
         Finished.Set;
   end Reader_Task;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Writer        : Writers.Releasable_Writer_Client;
      Piece         : Stream_Element_Array (1 .. Piece_Bytes);
      Position      : Stream_Element_Offset := 0;
      Unused_Reader : Reader_Access;
   begin
      Open_Pipe (Bank, Writer, Pipe_Reader);
      Unused_Reader := new Reader_Task;

      for Index in 1 .. Pieces loop
         for I in Piece'Range loop
            Piece (I) := Expected (Position + I - Piece'First);
         end loop;
         Writer.Write (Piece);
         Position := Position + Piece_Bytes;
      end loop;
      Writer.Close;

      select
         Finished.Wait;
      or
         delay Time_Limit;
         Ada.Text_IO.Put
           (": the reader stopped after" & Received'Image & " bytes");
         return False;
      end select;

      Pipe_Reader.Close;

      if Failure then
         Ada.Text_IO.Put
           (": a read failed after" & Received'Image & " bytes");
         return False;
      elsif Bad_Position >= 0 then
         Ada.Text_IO.Put
           (": byte" & Bad_Position'Image & " was" & Bad_Value'Image
            & ", not" & Expected (Bad_Position)'Image);
         return False;
      elsif Received /= Total_Bytes then
         Ada.Text_IO.Put
           (": read" & Received'Image & " bytes, not"
            & Stream_Element_Offset'Image (Total_Bytes));
         return False;
      end if;

      return True;
   exception
      when E : Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put
           (": a call failed: " & Ada.Exceptions.Exception_Message (E));
         return False;
   end Run;

   ------------------------
   -- Thread_Buffer_Test --
   ------------------------

   function Thread_Buffer_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Thread buffer test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Thread_Buffer_Test;

end Tests.Thread_Buffers;
