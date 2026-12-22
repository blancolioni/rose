with Rose.Interfaces.Processes.Replacement;

package Tests.Replacement is

   function Commit_When_Ready
     (Replacement : in out Rose.Interfaces.Processes.Replacement
        .Replacement_Object'Class)
      return Boolean;
   --  Commit Replacement once the old version is between calls again.
   --  It has just answered the new version's calls, through Previous,
   --  and may not be back at its receive yet (#926). False if it never
   --  is, or if Commit is.

   function Deferral_Test return Boolean;
   --  Calls deferred for each object (#1072), with the test server
   --  replaceable_test: make a second Held_Call object, start a helper
   --  that waits on each, and check that both objects still answer other
   --  calls while they hold the waits; answer the second object's and
   --  then the first's, each of which reaches only its own helper; and
   --  release the second object while a third helper waits on it, which
   --  fails that helper's call. Skipped without the Cap_Set_Service role.

   function Open_Calls_Test return Boolean;
   --  Open calls (ADR 0043, section 3; #1068), with two replaceable_test
   --  servers, A and B, whose Wait each defers: make an open call to A's
   --  Wait and then to B's, which both return at once with their
   --  numbers; answer B and then A with ordinary calls; and receive on
   --  every endpoint, which gives B's reply and then A's, each with its
   --  call's number and its answer. Then fill every open-call slot with
   --  calls to A's Wait, check that one more is refused, answer them all,
   --  and receive every reply. Skipped without the Cap_Set_Service role.

   function Replacement_Test return Boolean;

   function Replace_Auth_Test return Boolean;
   --  Launch auth against a test bank, make a user with it, and start a
   --  session. Replace auth with a new version, which is given Previous
   --  alone (ADR 0032, #831), and check that the user can log in through
   --  the old version's Auth cap, with its password and not with another,
   --  that the old Auth_Admin cap knows the name is taken, and that the
   --  user and the session from before still work. Auth is given a
   --  table of kinds, which the new version has too: a user it makes has
   --  a home that creates a record file (#1157). Skipped without a
   --  Replacer.

   function Replace_Kinds_Test return Boolean;
   --  Launch kinds against a test bank, and add the test's kinds and the
   --  zip kind's viewer to it. Replace it with a new version, which is
   --  given Previous alone (ADR 0032, #1157), and check that the new
   --  version has them, through the caps from before: it gives a kind's
   --  launch interface and the viewer's, refuses a kind it has, and a
   --  directory given the old Kind_Table creates a record file. Skipped
   --  without a Replacer.

   function Replace_Directory_Test return Boolean;
   --  Launch a directory against a test bank, with a file and an empty
   --  subdirectory in it, and keep writable and read-only caps to them.
   --  Replace the directory with a new version, which is given Previous
   --  alone (ADR 0032, #831), and check that the new version has the
   --  entries, that its caps to them work, and the caps from before, and
   --  that entries can still be created, renamed and deleted: deleting
   --  one that the old version created ends it. Skipped without a
   --  Replacer.

   function Replace_File_Test return Boolean;
   --  Replace a running file server through mem's Replacer (ADR 0032,
   --  #867), with a writer, a reader and a version open: after the
   --  handover, the writer still writes, the reader goes on from where it
   --  was, the version still commits, and the file has every byte.
   --  Skipped without the Replace_Process role.

   function Replace_Process_Test return Boolean;
   --  Replace a running replaceable_test server through mem's Replacer
   --  (ADR 0032, #866): its clients' caps reach the new version, which
   --  answers the call it deferred and a call made during the handover,
   --  and a refused replacement leaves the old version running, still
   --  owing its deferred call. Skipped without the Replace_Process role.
   --  The Replaceable interface (ADR 0032, #865), with the test server
   --  replaceable_test:
   --
   --  - launch one, and read its state twice, which is the same both
   --    times, and does not change what it serves;
   --  - get its caps, which are one cap set server Constructor, and check
   --    that it works;
   --  - launch a second one with the first's Replaceable as its Previous
   --    argument, and check that it serves the first one's name and count,
   --    and that the first one still serves the same.
   --
   --  Skipped without the Cap_Set_Service role, as when petal runs it.

   function Replace_User_Test return Boolean;
   --  Launch a user server, with a home directory, against a test bank,
   --  and start a session. Replace the server with a new version, which
   --  is given Previous alone (ADR 0032, #831), and check that the old
   --  version's User cap reaches the new version, which has the user's
   --  name, home directory and bank: a file can be created in the home
   --  directory, and both the session from before and a new one work.
   --  Skipped without a Replacer.

end Tests.Replacement;
