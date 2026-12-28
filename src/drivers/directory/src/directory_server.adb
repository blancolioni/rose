with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;
with System.Storage_Elements;

with Rose.Core.Directory_Client;
with Rose.Clock;
with Rose.Core.File_Client;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.Words;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Fixed_Directory;
with Rose.Interfaces.Files.Fixed_Directory.Client;
with Rose.Interfaces.Files.Kind_Table.Client;
with Rose.Interfaces.Files.Full_Directory;
with Rose.Interfaces.Files.Full_Directory.Server;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Replaceable.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Stream;
with Rose.Interfaces.Streams.Stream.Client;
with Rose.Interfaces.Text.Lines;

package body Directory_Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Files.Directory.File_Kind;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word_32;

   package Directory_Clients renames
     Rose.Interfaces.Files.Writable_Directory.Client;
   package File_Clients renames Rose.Interfaces.Files.Writable_File.Client;
   package Kinded renames Rose.Interfaces.Files.Full_Directory;
   package Kinded_Server renames
     Rose.Interfaces.Files.Full_Directory.Server;

   Text_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Text.Lines.Lines_Interface;
   --  The kind of an ordinary file, which the file command serves as text
   --  (ADR 0047, section 6).

   function Is_Ordinary_Kind
     (Kind : Rose.Objects.Endpoint_Id)
      return Boolean
   is (Kind = Text_Kind
       or else Kind = Rose.Interfaces.Files.File.File_Interface);
   --  True if Kind names an ordinary file.

   subtype Writable_Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   subtype Fixed_Directory_Class is
     Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class;

   Format : constant Rose.Words.Word_32 := 7;
   --  The version of this server's part of the state (#831):
   --
   --    the directory's identifier
   --    the number of entries, then for each, in the directory's order:
   --      the length of its name, then its characters
   --      its kind, a File_Kind
   --
   --  and, for entry I, counting from 1, the caps that it names:
   --
   --    Entry.I.Served     its Writable_File or Writable_Directory
   --    Entry.I.Control    its Replaceable
   --    Entry.I.Bank       its bank
   --    Entry.I.Read_Only  its File or Directory, if one was given out
   --
   --  After its kind, each entry has a Boolean, which is True for a
   --  directory that was linked in with Add_Directory (#1045). A special
   --  file (ADR 0035, section 3) names only Entry.I.Served, its Stream,
   --  and so does a linked directory, its Writable_Directory. Format 1 is
   --  format 2 without special files, and format 2 is format 3 without
   --  the Boolean and links, so a state in any of them is read.
   --
   --  After those, format 5 has each entry's kind (ADR 0047, section 1),
   --  an endpoint id, which is 0 for an ordinary file, and an entry of an
   --  older format is one.
   --
   --  Format 6 has the directory's times (ADR 0053) after its identifier,
   --  when it was created and when it last changed, and each entry's
   --  Added time after its kind. An older format's times are 0.
   --
   --  Format 7 has a Boolean after the Added time, which is True for a
   --  directory that was linked in with Add_Read_Only_Directory (ADR
   --  0078, section 2): its Entry.I.Served is its Directory. An older
   --  format's links are all writable.
   --
   --  The launch caps, Cap_Set_Service and the clock are its command's
   --  arguments, which Rose.Replacement hands over (#901).

   Max_Name_Length : constant := 64;
   --  The longest name, which petal and the commands share.

   type Entry_Record is
      record
         Name      : String (1 .. Max_Name_Length);
         Name_Last : Natural := 0;
         Kind      : Rose.Interfaces.Files.Directory.File_Kind;
         File      : File_Clients.Writable_File_Client;
         Child     : Directory_Clients.Writable_Directory_Client;
         --  The entry's writable interface: File for a file, and Child
         --  for a directory.
         Served    : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         --  The cap of the writable interface, which a version that took
         --  over opens File or Child with when it is created.
         Control   : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         --  The entry's Replaceable interface, which only the directory
         --  holds, for a new version of the file or directory (#867,
         --  #831).
         Bank_Ref  : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Bank      : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
         --  The entry's own bank, a sub-bank of the directory's, which
         --  its process was launched against, and its cap. Its Destroy
         --  ends the process, and any version that replaced it, when the
         --  entry is deleted.
         Read_Only : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         --  The read-only interface of the file or directory, made the
         --  first time it is asked for.
         Kept      : Boolean := False;
         --  Read_Only came from the state of the version that this one
         --  took over from, so the client that File or Child is didn't
         --  fetch it, and closing it doesn't delete it.
         Linked    : Boolean := False;
         --  A directory that this one didn't launch, but was given with
         --  Add_Directory (#1045): like a special file, it has no process,
         --  bank or Control of this directory's.
         Read_Only_Link : Boolean := False;
         Viewed    : Rose.Interfaces.Files.Directory.Client.Directory_Client;
         --  A linked directory that was given with Add_Read_Only_Directory
         --  (ADR 0078, section 2), whose cap, Served, is its Directory,
         --  and Viewed its client, in place of Child. It is handed out
         --  only as a Directory, through every view.
         Special   : Rose.Interfaces.Streams.Stream.Client.Stream_Client;
         --  A special file's Stream, whose cap is Served. A special file
         --  has no process, bank or Control of the directory's: it holds
         --  a cap that it was given, and hands it out (ADR 0035).
         Made_Read_Only : Boolean := False;
         --  An ordinary file that Make_Read_Only made read-only (ADR 0036,
         --  section 8): it is handed out as a File through every view,
         --  and Get_Writable_File fails for it.
         Of_Kind   : Rose.Objects.Endpoint_Id := 0;
         --  The kind of a file that was created as one, which its own
         --  command serves (ADR 0047, section 1), or 0 for an ordinary
         --  file, which the file command serves.
         Added     : Rose.Interfaces.Core.Units.Time := 0;
         --  When the entry was added. It is a special file's times, since
         --  a special file has no process to ask (ADR 0053, section 2).
      end record;

   --  The directory is one object, served with the user-mode IDL target
   --  (#528) through Full_Directory, whose own cap it gives
   --  no one: each right is the interface for it, and its Directory and
   --  Writable_Directory are the kinded ones (ADR 0047, section 1).

   type Directory_Object is limited new
     Kinded_Server.Full_Directory_Interface
     with null record;

   overriding function Tree_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Fixed_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Writable_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Kinded_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Kinded_Writable_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Rekinding_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Full_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Timestamped_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Entry_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id;
   --  The kind of the file Index: Text.Lines's id for an ordinary one.
   --  Raises if it isn't a file.

   overriding function Create_File_Of_Kind
     (Item : in out Directory_Object;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   --  Create Name as a file of Kind, launched by the command that Kinds
   --  gives for it, or as an ordinary file for Files.File's and
   --  Text.Lines's ids. Raises if the kind is unknown or the entry can't
   --  be made.

   overriding procedure Change_Kind
     (Item : in out Directory_Object;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id);
   --  Serve the ordinary file Name as a file of Kind, from its state
   --  (ADR 0074, section 8). Raises, changing nothing, if Name isn't an
   --  ordinary file, the kind is unknown, or its command can't start
   --  from the file's state.

   overriding function Entry_Count
     (Item : in out Directory_Object)
      return Natural;

   overriding function Entry_Name
     (Item  : in out Directory_Object;
      Index : Positive)
      return String;

   overriding function Entry_File_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind;

   overriding function Entry_Size
     (Item  : in out Directory_Object;
      Index : Positive)
      return System.Storage_Elements.Storage_Count;

   overriding function Entry_Created
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Core.Units.Time;

   overriding function Entry_Modified
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Core.Units.Time;
   --  The entry's times, which its file or directory gives, as it does its
   --  size, or for a special file when it was added (ADR 0053, section 2).
   --  Raises if there is no entry Index.

   overriding function Created
     (Item : in out Directory_Object)
      return Rose.Interfaces.Core.Units.Time;

   overriding function Modified
     (Item : in out Directory_Object)
      return Rose.Interfaces.Core.Units.Time;
   --  The directory's own times: it changes when an entry is added,
   --  removed or renamed (ADR 0053, section 3).

   overriding function Find_Entry
     (Item : in out Directory_Object;
      Name : String)
      return Natural;

   overriding function Entry_Kind_Of
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind;
   --  A directory is a branch, an ordinary file a leaf, and a special
   --  file another kind of entry (ADR 0042, section 2).

   overriding function Get_Branch
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Common.Tree.Tree_Object'Class;
   --  The Tree of the directory Index. Raises if it isn't a directory.

   overriding function Get_Leaf
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   --  The Readable of the file Index. Raises if it isn't a file.

   overriding function Get_Ordinary_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.File.File_Object'Class;

   overriding function Get_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class;

   overriding function Get_Writable_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;

   overriding function Get_Fixed_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Fixed_Directory_Class;
   --  The directory Index, which can't be changed through what this
   --  returns, but whose entries keep their rights (ADR 0036).

   overriding function Get_Special_Reader
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class;

   overriding function Get_Special_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Stream.Stream_Object'Class;
   --  Both raise if the entry isn't a special file. A Directory gives
   --  only the Reader, and a Fixed_Directory the Stream (ADR 0036).

   overriding function Get_Writable_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Writable_Directory_Class;

   overriding function Create_File
     (Item : in out Directory_Object;
      Name : String)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;

   overriding function Create_Directory
     (Item : in out Directory_Object;
      Name : String)
      return Writable_Directory_Class;

   overriding procedure Rename
     (Item : in out Directory_Object;
      From : String;
      To   : String);

   overriding procedure Delete_File
     (Item : in out Directory_Object;
      Name : String);

   overriding procedure Delete_Directory
     (Item : in out Directory_Object;
      Name : String);
   --  Remove the directory Name. One that this directory launched must be
   --  empty; one that was linked in can hold anything, since removing it
   --  only deletes this directory's caps for it (#2193).

   overriding procedure Add_Special_File
     (Item : in out Directory_Object;
      Name : String;
      File : in out Rose.Interfaces.Streams.Stream.Stream_Object'Class);
   --  Add Name as a special file that holds File. Raises if Name is
   --  already an entry, or is empty or too long.

   overriding function Linking_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding function Protecting_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Make_Read_Only
     (Item : in out Directory_Object;
      Name : String);
   --  Make the ordinary file Name read-only (ADR 0036, section 8). Raises
   --  if there is no entry Name, or it isn't an ordinary file.

   overriding procedure Add_Directory
     (Item      : in out Directory_Object;
      Name      : String;
      Directory : in out Writable_Directory_Class);
   --  Add Name as a directory that holds Directory, which this one didn't
   --  launch (#1045). Raises if Name is already an entry, or is empty or
   --  too long.

   overriding procedure Add_Read_Only_Directory
     (Item      : in out Directory_Object;
      Name      : String;
      Directory : in out Rose.Interfaces.Files.Directory
        .Directory_Object'Class);
   --  As Add_Directory, for a directory that is handed out only as a
   --  Directory (ADR 0078, section 2).

   procedure Link
     (Name      : String;
      Cap       : Rose.Capabilities.Capability;
      Read_Only : Boolean);
   --  Add Name as a linked directory whose cap is Cap: its Directory if
   --  Read_Only, and otherwise its Writable_Directory. Raises if Name is
   --  already an entry, or is empty or too long, or Cap is null.

   function Child_Count (Item : in out Entry_Record) return Natural;
   function Child_Created
     (Item : in out Entry_Record)
      return Rose.Interfaces.Core.Units.Time;
   function Child_Modified
     (Item : in out Entry_Record)
      return Rose.Interfaces.Core.Units.Time;
   function Child_Tree_Cap
     (Item : in out Entry_Record)
      return Rose.Capabilities.Capability;
   function Child_Directory_Cap
     (Item : in out Entry_Record)
      return Rose.Capabilities.Capability;
   --  Of the directory entry Item, through Viewed for a read-only link,
   --  and through Child for every other directory.

   Invoke_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  Storage arrays, and strings in requests, go through the invoke
   --  buffer; without one, Send_Storage_Array clears the cap of the
   --  invocation.

   Context       : aliased Rose.Server.Server_Context;
   The_Directory : aliased Directory_Object;
   Directory_Id  : Rose.Objects.Capability_Identifier := 0;
   --  The identifier that the directory had in the version that this one
   --  took over from, or 0.

   type Entry_Access is access Entry_Record;

   procedure Free is
     new Ada.Unchecked_Deallocation (Entry_Record, Entry_Access);

   package Entry_Vectors is
     new Ada.Containers.Vectors (Positive, Entry_Access);

   Entries : Entry_Vectors.Vector;
   --  The entries, in the directory's order. An entry holds clients,
   --  which can't be copied, so each is on the heap, and deleting an
   --  entry moves the ones after it down without copying them (#346).
   --  There is no limit on their number (#490).

   function Entry_Count return Natural
   is (Natural (Entries.Length));

   File_Launch_Cap      : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Directory_Launch_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Cap_Set_Service_Cap  : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Kinds_Cap            : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Kinds_Table          : Rose.Interfaces.Files.Kind_Table.Client
     .Kind_Table_Client;
   Clock_Cap            : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  Kinds_Cap's client, open if it isn't null.
   --  The launch interfaces of the file and directory commands, the
   --  cap set server's Constructor, which each entry is given, and the
   --  table of kinds, which each directory entry is given. Clock_Cap is
   --  the clock of the Clock_Service role, or null, which each entry is
   --  given too (ADR 0053, section 4).

   Last_Linking : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The Linking_Directory of the directory entry that was launched
   --  last, which Create_Directory gives to whoever made it (#2397). The
   --  reply takes a copy, and the next launch of a directory deletes
   --  this one, so that the directory keeps one at most.

   Created_Time  : Rose.Interfaces.Core.Units.Time := 0;
   Modified_Time : Rose.Interfaces.Core.Units.Time := 0;
   --  When the directory was created, and when an entry was last added,
   --  removed or renamed.

   Taken_Over : Boolean := False;
   --  The state was read, from an old version or a saved one, and gave
   --  the times.

   function Now return Rose.Interfaces.Core.Units.Time;
   --  The clock's real time, or 0 if there is no clock or it can't be
   --  read.

   procedure Changed;
   --  An entry was added, removed or renamed.

   function Add_Entry
     (Name    : String;
      Kind    : Rose.Interfaces.Files.Directory.File_Kind;
      Of_Kind : Rose.Objects.Endpoint_Id := 0;
      Launch  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability;
   --  Launch a file or directory, add it as Name, and return its
   --  writable interface; or return the existing entry Name if it has
   --  the same kind. Null if Name is another kind, or too long, or the
   --  launch fails. A file of a kind, Of_Kind, is launched with Launch.

   function Cap_Name
     (Index : Positive;
      Part  : String)
      return String;
   --  The name of the cap Part of entry Index in the state.

   function Find (Name : String) return Natural;
   --  The index of the entry Name, or 0 if there is none.

   function Insert_Entry
     (Name    : String;
      Kind    : Rose.Interfaces.Files.Directory.File_Kind;
      Of_Kind : Rose.Objects.Endpoint_Id;
      Launch  : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch a file or directory, and add it as the entry Name. False,
   --  with nothing added, if the launch fails.

   procedure Launch_Entry
     (Item   : in out Entry_Record;
      Launch : Rose.Capabilities.Capability;
      Saved  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability);
   --  Make a bank for a new entry, and launch the file or directory
   --  command against it, as Item.Kind says, or Launch for a file of a
   --  kind. A file starts from Saved, a reader of a saved state, if it
   --  isn't null. Raises Invocation_Error if either fails, and then
   --  destroys the bank, if there is one.

   procedure End_Process (Item : in out Entry_Record);
   --  End the process of Item, a file or directory that this directory
   --  launched, with its bank, and delete the caps for it. Destroy raises
   --  Invocation_Error if the process can't be ended, and then nothing
   --  changes.

   function Is_Kind
     (Index : Positive;
      Kind  : Rose.Interfaces.Files.Directory.File_Kind)
      return Boolean
   is (Index <= Entry_Count and then Entries (Index).Kind = Kind);

   procedure Remove_Entry (Index : Positive);
   --  End the process of entry Index, delete the caps for it, and remove
   --  the entry. Destroy raises Invocation_Error if the process can't be
   --  ended, and then nothing changes.

   -------------------
   -- Add_Directory --
   -------------------

   overriding procedure Add_Directory
     (Item      : in out Directory_Object;
      Name      : String;
      Directory : in out Writable_Directory_Class)
   is
      pragma Unreferenced (Item);
   begin
      Link (Name, Directory.Writable_Directory_Cap, Read_Only => False);
   end Add_Directory;

   ---------------
   -- Add_Entry --
   ---------------

   function Add_Entry
     (Name    : String;
      Kind    : Rose.Interfaces.Files.Directory.File_Kind;
      Of_Kind : Rose.Objects.Endpoint_Id := 0;
      Launch  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      Existing   : constant Natural := Find (Name);
      Saved_Name : String (1 .. Max_Name_Length);
      Saved_Last : Natural;
   begin
      if Existing > 0 then
         if Entries (Existing).Kind /= Kind
           or else Entries (Existing).Of_Kind /= Of_Kind
         then
            return Rose.Capabilities.Null_Capability;
         else
            return Entries (Existing).Served;
         end if;
      end if;

      if Name'Length = 0 or else Name'Length > Max_Name_Length then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  Name is in the invoke buffer, which the invocations below can
      --  overwrite.

      Saved_Name (1 .. Name'Length) := Name;
      Saved_Last := Name'Length;

      if not Insert_Entry
               (Saved_Name (1 .. Saved_Last), Kind, Of_Kind, Launch)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Entries.Last_Element.Served;
   end Add_Entry;

   -----------------------------
   -- Add_Read_Only_Directory --
   -----------------------------

   overriding procedure Add_Read_Only_Directory
     (Item      : in out Directory_Object;
      Name      : String;
      Directory : in out Rose.Interfaces.Files.Directory
        .Directory_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Link (Name, Directory.Directory_Cap, Read_Only => True);
   end Add_Read_Only_Directory;

   ----------------------
   -- Add_Special_File --
   ----------------------

   overriding procedure Add_Special_File
     (Item : in out Directory_Object;
      Name : String;
      File : in out Rose.Interfaces.Streams.Stream.Stream_Object'Class)
   is
      pragma Unreferenced (Item);
      Cap        : constant Rose.Capabilities.Capability := File.Stream_Cap;
      Saved_Name : String (1 .. Max_Name_Length);
      Saved_Last : Natural;
   begin
      if Name'Length = 0 or else Name'Length > Max_Name_Length then
         raise Constraint_Error with "add special file: bad name";
      elsif Find (Name) > 0 then
         raise Constraint_Error with "add special file: already an entry";
      elsif Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "add special file: no stream";
      end if;

      --  Name is in the invoke buffer, which opening the client below
      --  can overwrite.

      Saved_Name (1 .. Name'Length) := Name;
      Saved_Last := Name'Length;

      declare
         Added : constant Entry_Access := new Entry_Record;
      begin
         Added.Name (1 .. Saved_Last) := Saved_Name (1 .. Saved_Last);
         Added.Name_Last := Saved_Last;
         Added.Kind := Rose.Interfaces.Files.Directory.Special_File;
         Added.Served := Cap;
         Added.Special.Open (Cap);
         Entries.Append (Added);
      end;
      Changed;
      Entries.Last_Element.Added := Modified_Time;
   end Add_Special_File;

   -----------------
   -- Change_Kind --
   -----------------

   --  The new process starts from the old one's saved state as a new
   --  instance (Rose.Replacement.Restore), not as a new version of it:
   --  the old process's identity doesn't move, so the caps that clients
   --  hold to it fail once it ends (ADR 0074, section 8). It runs in a
   --  bank of its own, and the old process ends with its bank only once
   --  the new one has started, so a failure leaves the entry as it was.

   overriding procedure Change_Kind
     (Item : in out Directory_Object;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id)
   is
      pragma Unreferenced (Item);

      --  Name is in the invoke buffer, which the calls below overwrite,
      --  so only its index is kept.

      Index   : constant Natural := Find (Name);
      Of_Kind : constant Rose.Objects.Endpoint_Id :=
        (if Is_Ordinary_Kind (Kind) then 0 else Kind);
      Launch  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;

      procedure Delete_Launch;
      --  Delete the kind's launch interface, if there is one.

      -------------------
      -- Delete_Launch --
      -------------------

      procedure Delete_Launch is
      begin
         if Launch /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Launch);
         end if;
      end Delete_Launch;

   begin
      if Index = 0
        or else not Is_Kind (Index, Rose.Interfaces.Files.Directory
                                      .Ordinary_File)
      then
         raise Constraint_Error with "change kind: not an ordinary file";
      elsif Entries (Index).Of_Kind = Of_Kind then
         return;
      elsif Entries (Index).Control = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "change kind: no state";
      end if;

      if Of_Kind /= 0 then
         if Kinds_Cap = Rose.Capabilities.Null_Capability then
            raise Constraint_Error with "change kind: no kinds";
         end if;

         declare
            Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
              Kinds_Table.Launch_For (Kind);
         begin
            Launch := Program.Launch_Cap;
         end;
      end if;

      declare
         Old       : Entry_Access := Entries (Index);
         New_Entry : Entry_Access := new Entry_Record;
         Control   : Rose.Interfaces.Processes.Replaceable.Client
           .Replaceable_Client :=
             Rose.Interfaces.Processes.Replaceable.Client.From_Cap
               (Old.Control);
         State     : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := Control.State;
      begin
         New_Entry.Name := Old.Name;
         New_Entry.Name_Last := Old.Name_Last;
         New_Entry.Kind := Old.Kind;
         New_Entry.Of_Kind := Of_Kind;
         New_Entry.Made_Read_Only := Old.Made_Read_Only;
         New_Entry.Added := Old.Added;

         begin
            Launch_Entry (New_Entry.all, Launch, Saved => State.Reader_Cap);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               State.Release;
               Free (New_Entry);
               Delete_Launch;
               raise;
         end;

         State.Release;
         Delete_Launch;

         begin
            End_Process (Old.all);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               End_Process (New_Entry.all);
               Free (New_Entry);
               raise;
         end;

         Entries.Replace_Element (Index, New_Entry);
         Free (Old);
         Changed;
      end;
   end Change_Kind;

   -------------
   -- Changed --
   -------------

   procedure Changed is
   begin
      Modified_Time := Now;
   end Changed;

   --------------
   -- Cap_Name --
   --------------

   function Cap_Name
     (Index : Positive;
      Part  : String)
      return String
   is ("Entry."
       & Ada.Strings.Fixed.Trim (Positive'Image (Index), Ada.Strings.Left)
       & "." & Part);

   -----------------
   -- Child_Count --
   -----------------

   function Child_Count (Item : in out Entry_Record) return Natural is
   begin
      if Item.Read_Only_Link then
         return Item.Viewed.Entry_Count;
      else
         return Item.Child.Entry_Count;
      end if;
   end Child_Count;

   -------------------
   -- Child_Created --
   -------------------

   function Child_Created
     (Item : in out Entry_Record)
      return Rose.Interfaces.Core.Units.Time
   is
   begin
      if Item.Read_Only_Link then
         return Item.Viewed.Created;
      else
         return Item.Child.Created;
      end if;
   end Child_Created;

   -------------------------
   -- Child_Directory_Cap --
   -------------------------

   function Child_Directory_Cap
     (Item : in out Entry_Record)
      return Rose.Capabilities.Capability
   is
   begin
      if Item.Read_Only_Link then
         return Item.Viewed.Directory_Cap;
      else
         return Item.Child.Directory_Cap;
      end if;
   end Child_Directory_Cap;

   --------------------
   -- Child_Modified --
   --------------------

   function Child_Modified
     (Item : in out Entry_Record)
      return Rose.Interfaces.Core.Units.Time
   is
   begin
      if Item.Read_Only_Link then
         return Item.Viewed.Modified;
      else
         return Item.Child.Modified;
      end if;
   end Child_Modified;

   --------------------
   -- Child_Tree_Cap --
   --------------------

   function Child_Tree_Cap
     (Item : in out Entry_Record)
      return Rose.Capabilities.Capability
   is
   begin
      if Item.Read_Only_Link then
         return Item.Viewed.Tree_Cap;
      else
         return Item.Child.Tree_Cap;
      end if;
   end Child_Tree_Cap;

   ----------------------
   -- Create_Directory --
   ----------------------

   overriding function Create_Directory
     (Item : in out Directory_Object;
      Name : String)
      return Writable_Directory_Class
   is
      pragma Unreferenced (Item);
      Before : constant Natural := Entry_Count;
      Served : constant Rose.Capabilities.Capability :=
        Add_Entry (Name, Rose.Interfaces.Files.Directory.Directory);
   begin
      --  A directory made now is given as its Linking_Directory, which
      --  serves every Writable_Directory operation as well, so that its
      --  maker can link into it (#2397). One that was there already is
      --  given as its Writable_Directory, as before.

      if Entry_Count > Before
        and then Last_Linking /= Rose.Capabilities.Null_Capability
      then
         return Directory_Clients.From_Cap (Last_Linking);
      end if;
      return Directory_Clients.From_Cap (Served);
   end Create_Directory;

   -----------------
   -- Create_File --
   -----------------

   overriding function Create_File
     (Item : in out Directory_Object;
      Name : String)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return File_Clients.From_Cap
        (Add_Entry (Name, Rose.Interfaces.Files.Directory.Ordinary_File));
   end Create_File;

   -------------------------
   -- Create_File_Of_Kind --
   -------------------------

   --  The kind's launch interface comes from the table, and is deleted
   --  once the file is launched, as the directory keeps only the entry's
   --  caps.

   overriding function Create_File_Of_Kind
     (Item : in out Directory_Object;
      Name : String;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class
   is
      Launch     : Rose.Capabilities.Capability;
      Saved_Name : String (1 .. Max_Name_Length);
      Saved_Last : Natural;
   begin
      if Is_Ordinary_Kind (Kind) then
         return Item.Create_File (Name);
      elsif Kinds_Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "create file: no kinds";
      elsif Name'Length = 0 or else Name'Length > Max_Name_Length then
         raise Constraint_Error with "create file: bad name";
      end if;

      --  Name is in the invoke buffer, which the table's call overwrites.

      Saved_Name (1 .. Name'Length) := Name;
      Saved_Last := Name'Length;

      declare
         Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Kinds_Table.Launch_For (Kind);
      begin
         Launch := Program.Launch_Cap;
      end;

      declare
         Cap : constant Rose.Capabilities.Capability :=
           Add_Entry
             (Saved_Name (1 .. Saved_Last),
              Rose.Interfaces.Files.Directory.Ordinary_File, Kind, Launch);
      begin
         Rose.System_Calls.Delete_Cap (Launch);
         if Cap = Rose.Capabilities.Null_Capability then
            raise Constraint_Error with "create file: no entry made";
         end if;
         return File_Clients.From_Cap (Cap);
      end;
   end Create_File_Of_Kind;

   -------------------
   -- Create_Server --
   -------------------

   --  A version that took over opens the clients of the entries that the
   --  state had here, and not in Read_State, since opening a client
   --  calls its server.

   procedure Create_Server
     (File_Launch      : Rose.Capabilities.Capability;
      Directory_Launch : Rose.Capabilities.Capability;
      Kinds            : Rose.Capabilities.Capability;
      Cap_Set_Service  : Rose.Capabilities.Capability;
      Clock            : Rose.Capabilities.Capability;
      Served           : out Rose.Capabilities.Capability;
      Control          : out Rose.Capabilities.Capability;
      Linking          : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Last);

      Clock_Cap := Clock;
      if Clock /= Rose.Capabilities.Null_Capability then
         Rose.Clock.Open (Clock);
      end if;
      if not Taken_Over then
         Created_Time := Now;
         Modified_Time := Created_Time;
      end if;

      File_Launch_Cap := File_Launch;
      Directory_Launch_Cap := Directory_Launch;
      Kinds_Cap := Kinds;
      if Kinds /= Rose.Capabilities.Null_Capability then
         Kinds_Table.Open (Kinds);
      end if;
      Cap_Set_Service_Cap := Cap_Set_Service;

      for Item of Entries loop
         case Item.Kind is
            when Rose.Interfaces.Files.Directory.Special_File =>
               Item.Special.Open (Item.Served);
            when Rose.Interfaces.Files.Directory.Ordinary_File =>
               Item.Bank.Open (Item.Bank_Ref);
               Item.File.Open (Item.Served);
            when Rose.Interfaces.Files.Directory.Directory =>
               if not Item.Linked then
                  Item.Bank.Open (Item.Bank_Ref);
               end if;
               if Item.Read_Only_Link then
                  Item.Viewed.Open (Item.Served);
               else
                  Item.Child.Open (Item.Served);
               end if;
         end case;
      end loop;

      Kinded_Server.Attach (Context, The_Directory'Access, Directory_Id);
      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Served := The_Directory.Writable_Directory_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
      Linking := The_Directory.Protecting_Directory_Cap;
   end Create_Server;

   ----------------------
   -- Delete_Directory --
   ----------------------

   overriding procedure Delete_Directory
     (Item : in out Directory_Object;
      Name : String)
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Name);
   begin
      if Index = 0 then
         raise Constraint_Error with "delete: no such entry";
      elsif Entries (Index).Kind
        /= Rose.Interfaces.Files.Directory.Directory
      then
         raise Constraint_Error with "delete: not a directory";
      elsif not Entries (Index).Linked
        and then Child_Count (Entries (Index).all) > 0
      then
         raise Constraint_Error with "delete: the directory has entries";
      end if;

      Remove_Entry (Index);
   end Delete_Directory;

   -----------------
   -- Delete_File --
   -----------------

   overriding procedure Delete_File
     (Item : in out Directory_Object;
      Name : String)
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Name);
   begin
      if Index = 0 then
         raise Constraint_Error with "delete: no such entry";
      elsif Entries (Index).Kind = Rose.Interfaces.Files.Directory.Directory
      then
         raise Constraint_Error with "delete: not a file";
      end if;

      Remove_Entry (Index);
   end Delete_File;

   -------------
   -- Created --
   -------------

   overriding function Created
     (Item : in out Directory_Object)
      return Rose.Interfaces.Core.Units.Time
   is (Created_Time);

   -------------------
   -- Directory_Cap --
   -------------------

   overriding function Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Kinded_Directory_Interface));

   -----------------
   -- End_Process --
   -----------------

   procedure End_Process (Item : in out Entry_Record) is
   begin
      Item.Bank.Destroy;

      --  Closing the clients deletes their caps, including the read-only
      --  interface if the client fetched it, which it didn't if it came
      --  from an old version's state.

      Item.Bank.Close;
      if Item.Kind = Rose.Interfaces.Files.Directory.Ordinary_File then
         Item.File.Close;
      else
         Item.Child.Close;
      end if;

      if Item.Kept then
         Rose.System_Calls.Delete_Cap (Item.Read_Only);
      end if;
      if Item.Control /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Item.Control);
      end if;
   end End_Process;

   -----------------
   -- Entry_Count --
   -----------------

   overriding function Entry_Count
     (Item : in out Directory_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return Entry_Count;
   end Entry_Count;

   -------------------
   -- Entry_Created --
   -------------------

   overriding function Entry_Created
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Core.Units.Time
   is
      pragma Unreferenced (Item);
   begin
      if Index > Entry_Count then
         raise Constraint_Error with "entry created: no such entry";
      end if;

      declare
         Listed : Entry_Record renames Entries (Index).all;
      begin
         case Listed.Kind is
            when Rose.Interfaces.Files.Directory.Ordinary_File =>
               return Listed.File.Created;
            when Rose.Interfaces.Files.Directory.Directory =>
               return Child_Created (Listed);
            when Rose.Interfaces.Files.Directory.Special_File =>
               return Listed.Added;
         end case;
      end;
   end Entry_Created;

   ---------------------
   -- Entry_File_Kind --
   ---------------------

   overriding function Entry_File_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind
   is
      pragma Unreferenced (Item);
   begin
      if Index > Entry_Count then
         return Rose.Interfaces.Files.Directory.Special_File;
      else
         return Entries (Index).Kind;
      end if;
   end Entry_File_Kind;

   ----------------
   -- Entry_Kind --
   ----------------

   overriding function Entry_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Ordinary_File)
      then
         raise Constraint_Error with "entry kind: not a file";
      elsif Entries (Index).Of_Kind = 0 then
         return Text_Kind;
      else
         return Entries (Index).Of_Kind;
      end if;
   end Entry_Kind;

   -------------------
   -- Entry_Kind_Of --
   -------------------

   overriding function Entry_Kind_Of
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind
   is
      pragma Unreferenced (Item);
   begin
      if Index > Entry_Count then
         return Rose.Interfaces.Common.Tree.Other;
      end if;

      case Entries (Index).Kind is
         when Rose.Interfaces.Files.Directory.Directory =>
            return Rose.Interfaces.Common.Tree.Branch;
         when Rose.Interfaces.Files.Directory.Ordinary_File =>
            return Rose.Interfaces.Common.Tree.Leaf;
         when Rose.Interfaces.Files.Directory.Special_File =>
            return Rose.Interfaces.Common.Tree.Other;
      end case;
   end Entry_Kind_Of;

   --------------------
   -- Entry_Modified --
   --------------------

   overriding function Entry_Modified
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Core.Units.Time
   is
      pragma Unreferenced (Item);
   begin
      if Index > Entry_Count then
         raise Constraint_Error with "entry modified: no such entry";
      end if;

      declare
         Listed : Entry_Record renames Entries (Index).all;
      begin
         case Listed.Kind is
            when Rose.Interfaces.Files.Directory.Ordinary_File =>
               return Listed.File.Modified;
            when Rose.Interfaces.Files.Directory.Directory =>
               return Child_Modified (Listed);
            when Rose.Interfaces.Files.Directory.Special_File =>
               return Listed.Added;
         end case;
      end;
   end Entry_Modified;

   ----------------
   -- Entry_Name --
   ----------------

   overriding function Entry_Name
     (Item  : in out Directory_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Index > Entry_Count then
         return "";
      else
         declare
            Named : Entry_Record renames Entries (Index).all;
         begin
            return Named.Name (1 .. Named.Name_Last);
         end;
      end if;
   end Entry_Name;

   ----------------
   -- Entry_Size --
   ----------------

   overriding function Entry_Size
     (Item  : in out Directory_Object;
      Index : Positive)
      return System.Storage_Elements.Storage_Count
   is
      pragma Unreferenced (Item);
   begin
      if Is_Kind (Index, Rose.Interfaces.Files.Directory.Ordinary_File) then
         return Entries (Index).File.Size;
      else
         return 0;
      end if;
   end Entry_Size;

   ----------
   -- Find --
   ----------

   function Find (Name : String) return Natural is
   begin
      for Index in 1 .. Entry_Count loop
         declare
            Item : Entry_Record renames Entries (Index).all;
         begin
            if Item.Name (1 .. Item.Name_Last) = Name then
               return Index;
            end if;
         end;
      end loop;
      return 0;
   end Find;

   ----------------
   -- Find_Entry --
   ----------------

   overriding function Find_Entry
     (Item : in out Directory_Object;
      Name : String)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return Find (Name);
   end Find_Entry;

   -------------------------
   -- Fixed_Directory_Cap --
   -------------------------

   overriding function Fixed_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item,
          Kinded.Fixed_Directory_Interface));

   ------------------------
   -- Full_Directory_Cap --
   ------------------------

   overriding function Full_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of (Context, Item));

   ----------------
   -- Get_Branch --
   ----------------

   overriding function Get_Branch
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Common.Tree.Tree_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Directory) then
         raise Constraint_Error with "get branch: not a directory";
      end if;

      return Rose.Interfaces.Common.Tree.Client.From_Cap
        (Child_Tree_Cap (Entries (Index).all));
   end Get_Branch;

   -------------------
   -- Get_Directory --
   -------------------

   overriding function Get_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Directory) then
         return Rose.Interfaces.Files.Directory.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      declare
         Listed : Entry_Record renames Entries (Index).all;
      begin
         if Listed.Read_Only = Rose.Capabilities.Null_Capability then
            Listed.Read_Only := Child_Directory_Cap (Listed);
         end if;
         return Rose.Interfaces.Files.Directory.Client.From_Cap (Listed
           .Read_Only);
      end;
   end Get_Directory;

   -------------------------
   -- Get_Fixed_Directory --
   -------------------------

   overriding function Get_Fixed_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Fixed_Directory_Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Directory) then
         raise Constraint_Error with "get fixed directory: not a directory";
      elsif Entries (Index).Read_Only_Link then

         --  A read-only directory has no fixed view: its holder asks for
         --  its Directory (ADR 0078, section 2).

         return Rose.Interfaces.Files.Fixed_Directory.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      return Rose.Interfaces.Files.Fixed_Directory.Client.From_Cap
        (Entries (Index).Child.Fixed_Directory_Cap);
   end Get_Fixed_Directory;

   --------------
   -- Get_Leaf --
   --------------

   overriding function Get_Leaf
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Readable.Readable_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind
               (Index, Rose.Interfaces.Files.Directory.Ordinary_File)
      then
         raise Constraint_Error with "get leaf: not a file";
      end if;

      return Rose.Interfaces.Streams.Readable.Client.From_Cap
        (Entries (Index).File.Readable_Cap);
   end Get_Leaf;

   -----------------------
   -- Get_Ordinary_File --
   -----------------------

   overriding function Get_Ordinary_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.File.File_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind
               (Index, Rose.Interfaces.Files.Directory.Ordinary_File)
      then
         return Rose.Interfaces.Files.File.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      declare
         Listed : Entry_Record renames Entries (Index).all;
      begin
         if Listed.Read_Only = Rose.Capabilities.Null_Capability then
            Listed.Read_Only := Listed.File.File_Cap;
         end if;
         return Rose.Interfaces.Files.File.Client.From_Cap (Listed.Read_Only);
      end;
   end Get_Ordinary_File;

   ----------------------
   -- Get_Special_File --
   ----------------------

   overriding function Get_Special_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Stream.Stream_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Special_File)
      then
         raise Constraint_Error with "get special file: not a special file";
      end if;

      return Rose.Interfaces.Streams.Stream.Client.From_Cap
        (Entries (Index).Served);
   end Get_Special_File;

   ------------------------
   -- Get_Special_Reader --
   ------------------------

   overriding function Get_Special_Reader
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Is_Kind (Index, Rose.Interfaces.Files.Directory.Special_File)
      then
         raise Constraint_Error with "get special reader: not a special file";
      end if;

      return Rose.Interfaces.Streams.Reader.Client.From_Cap
        (Entries (Index).Special.Reader_Cap);
   end Get_Special_Reader;

   ----------------------------
   -- Get_Writable_Directory --
   ----------------------------

   overriding function Get_Writable_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Writable_Directory_Class
   is
      pragma Unreferenced (Item);
   begin
      if Is_Kind (Index, Rose.Interfaces.Files.Directory.Directory)
        and then not Entries (Index).Read_Only_Link
      then
         return Directory_Clients.From_Cap (Entries (Index).Served);
      else
         return Directory_Clients.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;
   end Get_Writable_Directory;

   -----------------------
   -- Get_Writable_File --
   -----------------------

   overriding function Get_Writable_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if Is_Kind (Index, Rose.Interfaces.Files.Directory.Ordinary_File)
        and then not Entries (Index).Made_Read_Only
      then
         return File_Clients.From_Cap (Entries (Index).Served);
      else
         return File_Clients.From_Cap (Rose.Capabilities.Null_Capability);
      end if;
   end Get_Writable_File;

   ------------------
   -- Insert_Entry --
   ------------------

   function Insert_Entry
     (Name    : String;
      Kind    : Rose.Interfaces.Files.Directory.File_Kind;
      Of_Kind : Rose.Objects.Endpoint_Id;
      Launch  : Rose.Capabilities.Capability)
      return Boolean
   is
      New_Entry : Entry_Access := new Entry_Record;
   begin
      New_Entry.Name (1 .. Name'Length) := Name;
      New_Entry.Name_Last := Name'Length;
      New_Entry.Kind := Kind;
      New_Entry.Of_Kind := Of_Kind;

      begin
         Launch_Entry (New_Entry.all, Launch);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Free (New_Entry);
            return False;
      end;

      Entries.Append (New_Entry);
      Changed;
      New_Entry.Added := Modified_Time;
      return True;
   end Insert_Entry;

   --------------------------
   -- Kinded_Directory_Cap --
   --------------------------

   overriding function Kinded_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Kinded_Directory_Interface));

   -----------------------------------
   -- Kinded_Writable_Directory_Cap --
   -----------------------------------

   overriding function Kinded_Writable_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Kinded_Writable_Directory_Interface));

   ------------------
   -- Launch_Entry --
   ------------------

   --  A file is the file command, Rose.Core.File (#867), and a directory
   --  the directory command, Rose.Core.Directory (#831). Each runs in a
   --  bank of its own, so that a new version of it, which is launched
   --  against the same bank, is ended with it too (ADR 0032, section 3).
   --  A subdirectory can create files and directories too, of the same
   --  kinds. A file of a kind is its kind's command, which takes the file
   --  command's arguments, so it is called as the file command is (ADR
   --  0047, section 1).

   procedure Launch_Entry
     (Item   : in out Entry_Record;
      Launch : Rose.Capabilities.Capability;
      Saved  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      Is_File  : constant Boolean :=
        Item.Kind = Rose.Interfaces.Files.Directory.Ordinary_File;
      Own      : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint : Rose.Capabilities.Capability;
   begin
      Own.Open (Rose.System_Calls.Own_Bank.Cap);
      declare
         Sub : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
      begin
         Item.Bank_Ref := Sub.Bank_Cap;
         Item.Bank.Open (Item.Bank_Ref);
      end;

      begin
         Launcher.Open
           (if Item.Of_Kind /= 0 then Launch
            elsif Is_File then File_Launch_Cap
            else Directory_Launch_Cap);
         Endpoint := Launcher.Launch_Command (Item.Bank.Bank_Cap);
         if Endpoint = Rose.Capabilities.Null_Capability then
            raise Rose.Interfaces.Objects.Invocation_Error
              with "cannot launch an entry";
         end if;

         if Is_File then
            Rose.Core.File_Client.Call
              (Endpoint        => Endpoint,
               Create_Endpoint =>
                 Rose.System_Calls.Create_Endpoint_Capability,
               Cap_Set_Service => Cap_Set_Service_Cap,
               Clock_Service   => Clock_Cap,
               Served          => Item.Served,
               Control         => Item.Control,
               Saved           => Saved);
            Item.File.Open (Item.Served);
         else
            declare
               Linking : Rose.Capabilities.Capability;
            begin
               Rose.Core.Directory_Client.Call
                 (Endpoint         => Endpoint,
                  Create_Endpoint  =>
                    Rose.System_Calls.Create_Endpoint_Capability,
                  Cap_Set_Service  => Cap_Set_Service_Cap,
                  Clock_Service    => Clock_Cap,
                  File_Launch      => File_Launch_Cap,
                  Directory_Launch => Directory_Launch_Cap,
                  Kinds            => Kinds_Cap,
                  Served           => Item.Served,
                  Control          => Item.Control,
                  Linking          => Linking);

               --  Whoever makes a directory may link into it, so
               --  Create_Directory gives the child's Linking_Directory,
               --  narrowed from its Protecting_Directory, which this
               --  directory doesn't keep (#2397). Linking into this one is
               --  another matter, through Add_Directory here (#1045).

               if Last_Linking /= Rose.Capabilities.Null_Capability then
                  Rose.System_Calls.Delete_Cap (Last_Linking);
               end if;
               Last_Linking :=
                 Rose.System_Calls.Ancestor_Cap
                   (Linking, Kinded.Linking_Directory_Interface);
               Rose.System_Calls.Delete_Cap (Linking);
            end;
            Item.Child.Open (Item.Served);
         end if;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Item.Bank.Destroy;
            Item.Bank.Close;
            raise;
      end;
   end Launch_Entry;

   ----------
   -- Link --
   ----------

   procedure Link
     (Name      : String;
      Cap       : Rose.Capabilities.Capability;
      Read_Only : Boolean)
   is
      Saved_Name : String (1 .. Max_Name_Length);
      Saved_Last : Natural;
   begin
      if Name'Length = 0 or else Name'Length > Max_Name_Length then
         raise Constraint_Error with "add directory: bad name";
      elsif Find (Name) > 0 then
         raise Constraint_Error with "add directory: already an entry";
      elsif Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "add directory: no directory";
      end if;

      --  Name is in the invoke buffer, which opening the client below
      --  can overwrite.

      Saved_Name (1 .. Name'Length) := Name;
      Saved_Last := Name'Length;

      declare
         Added : constant Entry_Access := new Entry_Record;
      begin
         Added.Name (1 .. Saved_Last) := Saved_Name (1 .. Saved_Last);
         Added.Name_Last := Saved_Last;
         Added.Kind := Rose.Interfaces.Files.Directory.Directory;
         Added.Linked := True;
         Added.Read_Only_Link := Read_Only;
         Added.Served := Cap;
         if Read_Only then
            Added.Viewed.Open (Cap);
         else
            Added.Child.Open (Cap);
         end if;
         Entries.Append (Added);
      end;
      Changed;
   end Link;

   ---------------------------
   -- Linking_Directory_Cap --
   ---------------------------

   overriding function Linking_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item,
          Kinded.Linking_Directory_Interface));

   --------------------
   -- Make_Read_Only --
   --------------------

   overriding procedure Make_Read_Only
     (Item : in out Directory_Object;
      Name : String)
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Name);
   begin
      if Index = 0 then
         raise Constraint_Error with "make read-only: no such entry";
      elsif Entries (Index).Kind
        /= Rose.Interfaces.Files.Directory.Ordinary_File
      then
         raise Constraint_Error with "make read-only: not an ordinary file";
      end if;

      Entries (Index).Made_Read_Only := True;
   end Make_Read_Only;

   --------------
   -- Modified --
   --------------

   overriding function Modified
     (Item : in out Directory_Object)
      return Rose.Interfaces.Core.Units.Time
   is (Modified_Time);

   ---------
   -- Now --
   ---------

   --  A clock that can't be read gives 0, as no clock does, rather than
   --  failing the change that wanted the time.

   function Now return Rose.Interfaces.Core.Units.Time is
   begin
      if not Rose.Clock.Is_Open then
         return 0;
      end if;
      return Rose.Interfaces.Core.Units.Time (Rose.Clock.Realtime);
   exception
      when Program_Error =>
         return 0;
   end Now;

   ------------------------------
   -- Protecting_Directory_Cap --
   ------------------------------

   overriding function Protecting_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Protecting_Directory_Interface));

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "directory: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Directory_Id);
      if Version >= 6 then
         Rose.Interfaces.Core.Units.Time'Read (Stream, Created_Time);
         Rose.Interfaces.Core.Units.Time'Read (Stream, Modified_Time);
      end if;
      Taken_Over := True;
      Natural'Read (Stream, Count);

      for Index in 1 .. Count loop
         declare
            Item   : constant Entry_Access := new Entry_Record;
            Length : Natural;
         begin
            Natural'Read (Stream, Length);
            if Length = 0 or else Length > Max_Name_Length then
               raise Rose.Replacement.Bad_State with "directory: bad name";
            end if;
            for I in 1 .. Length loop
               Character'Read (Stream, Item.Name (I));
            end loop;
            Item.Name_Last := Length;
            Rose.Interfaces.Files.Directory.File_Kind'Read (Stream, Item.Kind);
            if Version >= 3 then
               Boolean'Read (Stream, Item.Linked);
            end if;
            if Version >= 4 then
               Boolean'Read (Stream, Item.Made_Read_Only);
            end if;
            if Version >= 5 then
               Rose.Objects.Endpoint_Id'Read (Stream, Item.Of_Kind);
            end if;
            if Version >= 6 then
               Rose.Interfaces.Core.Units.Time'Read (Stream, Item.Added);
            end if;
            if Version >= 7 then
               Boolean'Read (Stream, Item.Read_Only_Link);
            end if;

            Item.Served := Named.Cap (Cap_Name (Index, "Served"));
            Item.Control := Named.Cap (Cap_Name (Index, "Control"));
            Item.Bank_Ref := Named.Cap (Cap_Name (Index, "Bank"));
            Item.Read_Only := Named.Cap (Cap_Name (Index, "Read_Only"));
            Item.Kept := Item.Read_Only /= Rose.Capabilities.Null_Capability;

            if Item.Served = Rose.Capabilities.Null_Capability
              or else
                (Item.Kind /= Rose.Interfaces.Files.Directory.Special_File
                 and then not Item.Linked
                 and then
                   (Item.Control = Rose.Capabilities.Null_Capability
                    or else Item.Bank_Ref = Rose.Capabilities.Null_Capability))
            then
               raise Rose.Replacement.Bad_State
                 with "directory: no caps for " & Item.Name (1 .. Length);
            end if;

            Entries.Append (Item);
         end;
      end loop;
   end Read_State;

   -----------------------------
   -- Rekinding_Directory_Cap --
   -----------------------------

   overriding function Rekinding_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Rekinding_Directory_Interface));

   ------------------
   -- Remove_Entry --
   ------------------

   procedure Remove_Entry (Index : Positive) is
      Removed : Entry_Access := Entries (Index);
      Item    : Entry_Record renames Removed.all;
   begin
      if Item.Kind = Rose.Interfaces.Files.Directory.Special_File
        or else Item.Linked
      then

         --  The directory didn't launch the server, so it doesn't end
         --  it: closing the client deletes the directory's caps for the
         --  stream or the linked directory, Served among them (ADR 0035,
         --  section 3; #1045).

         if Item.Read_Only_Link then
            Item.Viewed.Close;
            if Item.Kept then
               Rose.System_Calls.Delete_Cap (Item.Read_Only);
            end if;
         elsif Item.Linked then
            Item.Child.Close;
            if Item.Kept then
               Rose.System_Calls.Delete_Cap (Item.Read_Only);
            end if;
         else
            Item.Special.Close;
         end if;
         Entries.Delete (Index);
         Free (Removed);
         Changed;
         return;
      end if;

      End_Process (Item);

      Entries.Delete (Index);
      Free (Removed);
      Changed;
   end Remove_Entry;

   ------------
   -- Rename --
   ------------

   --  Only the entry's name changes, so the file or directory process is
   --  the same, and the caps that clients hold to it keep working (#425).
   --  A failure raises, which the generated server sends back as an
   --  error.

   overriding procedure Rename
     (Item : in out Directory_Object;
      From : String;
      To   : String)
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (From);
   begin
      if Index = 0 then
         raise Constraint_Error with "rename: no such entry";
      elsif To'Length = 0 or else To'Length > Max_Name_Length then
         raise Constraint_Error with "rename: bad name";
      elsif Find (To) /= 0 then
         raise Constraint_Error with "rename: the name is in use";
      end if;

      Entries (Index).Name (1 .. To'Length) := To;
      Entries (Index).Name_Last := To'Length;
      Changed;
   end Rename;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ---------------------
   -- Timestamped_Cap --
   ---------------------

   overriding function Timestamped_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item,
          Kinded.Timestamped_Interface));

   --------------
   -- Tree_Cap --
   --------------

   overriding function Tree_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item,
          Kinded.Tree_Interface));

   ----------------------------
   -- Writable_Directory_Cap --
   ----------------------------

   overriding function Writable_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Kinded_Server.Cap_Of
         (Context, Item, Kinded.Rekinding_Directory_Interface));

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Kinded_Server.Identifier_Of (Context, The_Directory'Access));
      Rose.Interfaces.Core.Units.Time'Write (Stream, Created_Time);
      Rose.Interfaces.Core.Units.Time'Write (Stream, Modified_Time);
      Natural'Write (Stream, Entry_Count);

      for Index in 1 .. Entry_Count loop
         declare
            Item : Entry_Record renames Entries (Index).all;
         begin
            Natural'Write (Stream, Item.Name_Last);
            for I in 1 .. Item.Name_Last loop
               Character'Write (Stream, Item.Name (I));
            end loop;
            Rose.Interfaces.Files.Directory.File_Kind'Write (Stream, Item
              .Kind);
            Boolean'Write (Stream, Item.Linked);
            Boolean'Write (Stream, Item.Made_Read_Only);
            Rose.Objects.Endpoint_Id'Write (Stream, Item.Of_Kind);
            Rose.Interfaces.Core.Units.Time'Write (Stream, Item.Added);
            Boolean'Write (Stream, Item.Read_Only_Link);

            Named.Add (Cap_Name (Index, "Served"), Item.Served);
            if Item.Kind /= Rose.Interfaces.Files.Directory.Special_File
              and then not Item.Linked
            then
               Named.Add (Cap_Name (Index, "Control"), Item.Control);
               Named.Add (Cap_Name (Index, "Bank"), Item.Bank_Ref);
            end if;
            if Item.Read_Only /= Rose.Capabilities.Null_Capability then
               Named.Add (Cap_Name (Index, "Read_Only"), Item.Read_Only);
            end if;
         end;
      end loop;
   end Write_State;

end Directory_Server;
