with Ada.Streams;
with Ada.Strings.Wide_Wide_Unbounded;
with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Code_Points;
with Rose.Lists.Code_Points;
with Rose.UTF_8;

with Test_Pipes; use Test_Pipes;

package body Test_Code_Points is

   use Ada.Strings.Wide_Wide_Unbounded;
   use System.Storage_Elements;
   use type Ada.Streams.Stream_Element_Array;
   use type Ada.Streams.Stream_Element_Offset;

   package Code_Lists renames Rose.Lists.Code_Points;

   function WWC (Code : Natural) return Wide_Wide_Character
   is (Wide_Wide_Character'Val (Code));

   Edges : constant Wide_Wide_String :=
     (WWC (0), WWC (16#7F#), WWC (16#80#), WWC (16#7FF#), WWC (16#800#),
      WWC (16#D7FF#), WWC (16#E000#), WWC (16#FFFD#), WWC (16#FFFF#),
      WWC (16#1_0000#), WWC (16#10_FFFF#));
   --  The values at each end of each length of UTF-8, and either side of
   --  the surrogates.

   procedure Reset (Channel : in out Pipe);
   --  Empty Channel.

   function Read_All
     (Channel  : in out Pipe;
      Capacity : Storage_Count)
      return Wide_Wide_String;
   --  Every code point of Channel, read with a cursor of Capacity.

   function Refuses (Bytes : Storage_Array) return Boolean;
   --  A cursor over Bytes raises Format_Error before the end.

   --------------
   -- Read_All --
   --------------

   function Read_All
     (Channel  : in out Pipe;
      Capacity : Storage_Count)
      return Wide_Wide_String
   is
      Input  : Code_Lists.Cursor (Channel'Access, Capacity);
      Result : Unbounded_Wide_Wide_String;
   begin
      Input.Start;
      while Input.Has_Element loop
         Append (Result, Input.Element);
         Input.Next;
      end loop;
      return To_Wide_Wide_String (Result);
   end Read_All;

   -------------
   -- Refuses --
   -------------

   function Refuses (Bytes : Storage_Array) return Boolean is
      Channel : aliased Pipe;
      Input   : Code_Lists.Cursor (Channel'Access, 16);
   begin
      Channel.Put_Bytes (Bytes);
      Input.Start;
      while Input.Has_Element loop
         Input.Next;
      end loop;
      return False;
   exception
      when Rose.Lists.Format_Error =>
         return True;
   end Refuses;

   -----------
   -- Reset --
   -----------

   procedure Reset (Channel : in out Pipe) is
   begin
      Channel.Last := 0;
      Channel.Next := 1;
   end Reset;

   ---------
   -- Run --
   ---------

   procedure Run (Failures : in out Natural) is

      procedure Check (OK : Boolean; Name : String);

      -----------
      -- Check --
      -----------

      procedure Check (OK : Boolean; Name : String) is
      begin
         if OK then
            Ada.Text_IO.Put_Line ("PASS code points: " & Name);
         else
            Ada.Text_IO.Put_Line ("FAIL code points: " & Name);
            Failures := Failures + 1;
         end if;
      end Check;

      Channel : aliased Pipe;

   begin
      Check (Rose.Code_Points.Is_Code_Point (WWC (0))
             and then Rose.Code_Points.Is_Code_Point (WWC (16#D7FF#))
             and then not Rose.Code_Points.Is_Code_Point (WWC (16#D800#))
             and then not Rose.Code_Points.Is_Code_Point (WWC (16#DFFF#))
             and then Rose.Code_Points.Is_Code_Point (WWC (16#E000#))
             and then Rose.Code_Points.Is_Code_Point (WWC (16#10_FFFF#))
             and then not Rose.Code_Points.Is_Code_Point (WWC (16#11_0000#))
             and then not Rose.Code_Points.Is_Code_Point
                            (Wide_Wide_Character'Last),
             "a code point is a scalar value");

      --  The edges, through a writer of 5 bytes and a cursor of 3, over a
      --  pipe that gives 7 bytes to a read, so that code points are split
      --  between reads and between buffers.

      declare
         Output : Code_Lists.Writer (Channel'Access, 5);
      begin
         Output.Put (Edges);
         Output.Flush;
      end;
      Check (Read_All (Channel, 3) = Edges, "the edges round trip");

      --  The bytes are UTF-8, with no header (ADR 0048, section 5).

      Reset (Channel);
      declare
         Output : Code_Lists.Writer
           (Channel'Access, Code_Lists.Default_Capacity);
      begin
         Output.Put ('a');
         Output.Put (WWC (16#E9#));
         Output.Put (WWC (16#20AC#));
         Output.Put (WWC (16#1_F600#));
         Check (Channel.Last = 0, "the writer keeps what fits");
         Output.Flush;
      end;
      Check (Channel.Data (1 .. Channel.Last)
             = (16#61#, 16#C3#, 16#A9#, 16#E2#, 16#82#, 16#AC#,
                16#F0#, 16#9F#, 16#98#, 16#80#),
             "the bytes are UTF-8");

      Reset (Channel);
      declare
         Output : Code_Lists.Writer (Channel'Access, 16);
      begin
         Output.Flush;
      end;
      Check (Channel.Last = 0, "empty text is no bytes");
      Check (Read_All (Channel, 16) = "", "no bytes are empty text");

      --  A writer too small for a code point sends it by itself.

      Reset (Channel);
      declare
         Output : Code_Lists.Writer (Channel'Access, 1);
      begin
         Output.Put (Edges);
         Output.Flush;
      end;
      Check (Read_All (Channel, 1) = Edges,
             "a writer and a cursor of one byte");

      --  A character split between two reads decodes once.

      Reset (Channel);
      Channel.Chunk := 1;
      Channel.Put_Bytes ((16#E2#, 16#82#, 16#AC#));
      Check (Read_All (Channel, 64) = (1 => WWC (16#20AC#)),
             "a character split between reads decodes once");
      Channel.Chunk := 7;

      --  Every scalar value, in blocks that fit the pipe.

      declare
         Block  : constant := 16#2000#;
         Wrong  : Natural := 0;
         Count  : Natural := 0;
      begin
         Channel.Chunk := 4093;
         for First in 0 .. 16#10_FFFF# / Block loop
            Reset (Channel);
            declare
               Text  : Wide_Wide_String (1 .. Block);
               Last  : Natural := 0;
            begin
               for Code in First * Block .. First * Block + Block - 1 loop
                  if Rose.UTF_8.Is_Character (Code) then
                     Last := Last + 1;
                     Text (Last) := WWC (Code);
                  end if;
               end loop;

               declare
                  Output : Code_Lists.Writer
                    (Channel'Access, Code_Lists.Default_Capacity);
               begin
                  Output.Put (Text (1 .. Last));
                  Output.Flush;
               end;

               if Read_All (Channel, Code_Lists.Default_Capacity)
                 /= Text (1 .. Last)
               then
                  Wrong := Wrong + 1;
               end if;
               Count := Count + Last;
            end;
         end loop;
         Channel.Chunk := 7;
         Check (Wrong = 0 and then Count = 16#11_0000# - 16#800#,
                "every scalar value round trips");
      end;

      --  Putting a value that isn't a code point puts nothing.

      Reset (Channel);
      declare
         Output : Code_Lists.Writer (Channel'Access, 16);
      begin
         begin
            Output.Put ("ab" & WWC (16#D800#));
            Check (False, "a surrogate is refused");
         exception
            when Constraint_Error =>
               Check (True, "a surrogate is refused");
         end;
         begin
            Output.Put ("a" & WWC (16#11_0000#));
            Check (False, "a value past 16#10_FFFF# is refused");
         exception
            when Constraint_Error =>
               Check (True, "a value past 16#10_FFFF# is refused");
         end;
         Output.Flush;
      end;
      Check (Channel.Last = 0, "a refused text puts none of it");

      --  Bytes that aren't UTF-8 are refused.

      Check (not Refuses ((16#61#, 16#C3#, 16#A9#, 16#F4#, 16#8F#, 16#BF#,
                           16#BF#)),
             "valid UTF-8 is read");
      Check (Refuses ((16#C0#, 16#80#)) and then Refuses ((16#C1#, 16#BF#)),
             "an overlong form of two bytes is refused");
      Check (Refuses ((16#E0#, 16#80#, 16#80#))
             and then Refuses ((16#E0#, 16#9F#, 16#BF#)),
             "an overlong form of three bytes is refused");
      Check (Refuses ((16#F0#, 16#80#, 16#80#, 16#80#))
             and then Refuses ((16#F0#, 16#8F#, 16#BF#, 16#BF#)),
             "an overlong form of four bytes is refused");
      Check (Refuses ((16#ED#, 16#A0#, 16#80#))
             and then Refuses ((16#ED#, 16#BF#, 16#BF#)),
             "an encoded surrogate is refused");
      Check (Refuses ((16#F4#, 16#90#, 16#80#, 16#80#))
             and then Refuses ((1 => 16#F5#))
             and then Refuses ((1 => 16#FF#)),
             "a code point past 16#10_FFFF# is refused");
      Check (Refuses ((16#61#, 16#80#))
             and then Refuses ((1 => 16#BF#)),
             "a continuation byte with no start is refused");
      Check (Refuses ((16#61#, 16#E2#, 16#82#))
             and then Refuses ((1 => 16#C3#))
             and then Refuses ((16#F0#, 16#9F#, 16#98#)),
             "a sequence cut short by the end is refused");
      Check (Refuses ((16#E2#, 16#41#, 16#AC#))
             and then Refuses ((16#C3#, 16#C3#, 16#A9#)),
             "a sequence broken off by another byte is refused");
   end Run;

end Test_Code_Points;
