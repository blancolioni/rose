with Petal.Command_Lines;

package Petal.Completion_Words is

   --  The word that Tab completes in a command line, and what it stands
   --  for (#791). This is plain Ada, so it is tested on the host.

   subtype Slice is Petal.Command_Lines.Slice;

   type Word_Kind is
     (No_Word,
      --  Nothing completes: a word in quotes, a job's name after &, a
      --  short option, sudo's categories, which petal has no list of, or
      --  toolbar's END or WIDTH.
      Command_Word,
      --  A command's name: the first word, the first after a |, or the
      --  first after the prefixes "sudo CATEGORIES" and "toolbar END
      --  WIDTH".
      Option_Word,
      --  An option of Command, after its "--".
      Root_Word,
      --  A named directory, after the "//" of a word with no other "/".
      Path_Word);
      --  An entry of the directory Directory, which is "" for the
      --  current one.

   type Completion_Word is
      record
         Kind      : Word_Kind := No_Word;
         Start     : Natural := 0;
         --  Where the part that the candidates replace starts, counted
         --  from 0, as the interpreter's Completion_Start gives it.
         Prefix    : Slice;
         --  That part, which the candidates start with.
         Command   : Slice;
         --  For Option_Word, the command's name.
         Directory : Slice;
         --  For Path_Word, the path before the name, with its "/" at the
         --  end; empty for the current directory.
      end record;

   function Find_Word
     (Line   : String;
      Cursor : Natural)
      return Completion_Word;
   --  The word of Line that ends at Cursor, which counts the characters
   --  before it, and what it stands for. A word after "> " or ">> " is a
   --  path.

end Petal.Completion_Words;
