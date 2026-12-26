with Ada.Streams;

with Rose.Keys;

generic
   with procedure Put (Text : String);
   --  Write Text to the console's screen: the echo of what is typed.
   with function Interrupt return Boolean;
   --  Ctrl-C was typed: send Interrupt to the job that reads (#1076).
   --  True if it reached a process that doesn't ignore it. With line
   --  editing off, a Ctrl-C that reached nothing is kept as a key
   --  (#1579).
package Text_Console.Line_Discipline is

   --  The console's line discipline (#397, #454, #734). With line editing
   --  on, it echoes what is typed, acts on control characters, and a Read
   --  returns only whole lines. With line editing off, it keeps the keys
   --  for Read_Key, and nothing is echoed.
   --
   --  What is typed stays in the console's memory only until it is read
   --  or dropped (#1059), and that memory is never saved by a checkpoint
   --  (Rose.Unsaved_Memory, #1132): the console is persistent, and what
   --  is typed may be a password.

   procedure On_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set);
   --  Take in a key from the keyboard.

   function Ready return Boolean;
   --  True if a Read can go ahead: with line editing on, if there are
   --  whole lines to read, or an end of file, and with it off, if a key
   --  that is a character has been typed.

   procedure Take
     (Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
     with Pre => Ready;
   --  With line editing on, take the whole lines into Buffer, as many as
   --  fit, or an end of file as nothing (Last < Buffer'First). With it
   --  off, take the keys that have been typed, as many as fit, and give
   --  the characters among them, in UTF-8 (#742). A character whose bytes
   --  don't all fit is left for the next Take.

   function Key_Ready return Boolean;
   --  True if line editing is off, and a key has been typed.

   procedure Take_Key
     (Key       : out Rose.Keys.Key_Code;
      Modifiers : out Rose.Keys.Modifier_Set)
     with Pre => Key_Ready;
   --  Take the first key that was typed.

   function Editing return Boolean;

   procedure Set_Editing (Enabled : Boolean);
   --  Turn line editing on or off. When it is turned on, the keys that
   --  haven't been read become the line being typed, in order, and are
   --  echoed, except a Ctrl-C, which is dropped (#2284). When it is
   --  turned off, what was typed and not read becomes keys, in order:
   --  the complete lines, an end of file, and the line being typed,
   --  which is erased from the screen (#1576).

   procedure Set_Echo (Enabled : Boolean);
   --  Echo what is typed, with line editing on, or not.

   function Echoing return Boolean;
   --  True if what is typed is echoed, with line editing on.

   procedure Discard_Input;
   --  Drop everything typed that hasn't been read: the lines, the line
   --  being typed, an end of file, and the keys typed with line editing
   --  off. Echo and line editing stay as they are. After a restore, the
   --  input is what was typed before the checkpoint, and may be part of
   --  a password (#523). The program reading it was restored too, so the
   --  modes it set still hold. What was typed is in unsaved memory, so it
   --  should be zeros by then: if it isn't, a trace event says that a
   --  checkpoint saved it (#1132).

   procedure End_Input;
   --  Drop everything typed that hasn't been read, as Discard_Input does,
   --  and then end the input, as Ctrl-D typed at the start of a line
   --  does: with line editing on, the next Read gives an end of file, and
   --  with it off, the next key is Ctrl-D. A front end such as prompt
   --  takes that as the end of the session's input, and the session ends
   --  as at logout: this is how the console signs out the session
   --  signed in at it (#1715).

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write whether line editing and echo are on, for a new version of
   --  the console to take over (#1094). What was typed and not read isn't
   --  written: it may be a password, and the new version starts with
   --  nothing typed, as a restore does (#523).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Read what Write_State wrote.

end Text_Console.Line_Discipline;
