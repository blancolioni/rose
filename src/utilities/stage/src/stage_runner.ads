package Stage_Runner is

   --  The runner of one command in a pipeline (ADR 0055, section 2), or
   --  of a background job (ADR 0002, section 8, as amended by #142).
   --  Petal calls stage's command endpoint two or three times:
   --
   --    1. With the command's endpoint, as cap 0, and up to three caps to
   --       release when the command ends, such as the writer of the pipe
   --       that the command writes to. For a background job, its first
   --       word is 1, and cap 1 is the cap to report the end to, before
   --       the caps to release. Stage replies at once.
   --
   --    2. With the command's launch call, exactly as petal would make it
   --       (ADR 0002, ADR 0052; Rose.Command_Line.Launch). Stage keeps its
   --       words, caps and buffer, replies at once, as a command that
   --       completed would, and calls the command with them, lending its
   --       own copy of the buffer. When the command replies, stage
   --       releases the caps of the first call, in order.
   --
   --    3. To wait for that. Stage answers with the command's reply: its
   --       first word, zero if the command completed, and, if it failed,
   --       the length of its message, which goes into the buffer that the
   --       call lends writable. If the call to the command itself failed,
   --       this call fails with the same error. Then stage ends.
   --
   --  For a background job, petal makes no third call. Stage reports the
   --  end instead, by calling the cap it was given with four words: the
   --  command's first word, the length of its message, 1 if the call to
   --  the command itself failed, or 0, and 1 if the last cap to release
   --  was already gone, as for petal's Wait, or 0. A stage of a pipeline
   --  in the background reports its end this way too (#1723). A message
   --  is lent read-only, as the call's buffer. Stage ends when petal
   --  replies, or if the call fails.
   --
   --  A first call without a command endpoint is not from petal: it fails,
   --  with a message.

   procedure Run;

end Stage_Runner;
