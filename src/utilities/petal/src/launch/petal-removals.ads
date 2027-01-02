with Rose.Capabilities;

package Petal.Removals is

   --  What petal gives an in Common.Removable argument that is given a
   --  path (ADR 0057, section 8; #1432): an object that petal's server
   --  task serves, as it serves pipes (Petal.Pipes), whose Remove deletes
   --  one entry from one directory with the directory's own Delete_File,
   --  so a directory that refuses a removal refuses it here too. It holds
   --  petal's grant of the directory and the entry's name, and nothing
   --  else: it isn't a file, and claims nothing that a file has.
   --
   --  For a URL, it gives what the URL's scheme resolves the word to,
   --  which the scheme's process serves: http's is a DELETE that an
   --  http_writer sends. Petal holds it, and gives the command only its
   --  Removable interface.
   --
   --  A removal lasts until the command it was bound for has ended.

   Max_Removals : constant := 4;

   procedure Find
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean);
   --  A removal of the file at Path, whose directory is found as an in
   --  Writable_Directory argument's is, and whose name is found in it
   --  exactly (#2029), or, if Path starts with a scheme in petal's table,
   --  the removal that the scheme makes for it. Removable is the cap of
   --  its Removable interface, which Discard_All deletes, so the caller
   --  never does. Found is False, with Error saying why, if there is no
   --  such entry, if it isn't a file, if the directory can't be changed,
   --  or if the scheme can't resolve the URL.

   function Error return String;
   --  Why the last Find found nothing.

   function Held return Boolean;
   --  Find has made a removal since Discard_All. A background job can't
   --  have one, as it can't have petal's files (Petal.Session.Holds_Files).

   procedure Discard_All;
   --  Stop serving the removals that Find has made, so that a Remove that
   --  still comes fails, and release the URLs' removals, once the command
   --  they were bound for has ended.
   --  It is called before Petal.Session.Release_Files, which deletes the
   --  grants that they hold.

end Petal.Removals;
