with Rose.Objects;

with Rose.Interfaces.Streams.Reader;

package Exec.Library is

   --  The installed programs, each numbered from 1, in the order they
   --  were installed. Exec.Server serves a Launch interface for each.

   procedure Set_Region (Region : Rose.Capabilities.Capability);
   --  Keep the images in Region, the cap of a Region interface.

   function Install
     (ELF_Image  : in out Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Name       : String;
      Caps       : Rose.Capabilities.Capability_Array)
     return Rose.Objects.Capability_Identifier;
   --  Install the program in ELF_Image, and return its number, or 0 if
   --  there is no room for it.

   function Update
     (ELF_Image  : in out Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Name       : String;
      Caps       : Rose.Capabilities.Capability_Array;
      Changed    : out Boolean)
     return Rose.Objects.Capability_Identifier;
   --  Install ELF_Image as the new version of the program installed as
   --  Name (#829). With no Caps, the new version has the installed
   --  version's install caps, which move to it, since the retired
   --  version's launch caps launch the newest version (#1094). If its
   --  image is the same, and Caps is empty, return the installed
   --  version's number, with Changed False. Otherwise install it, retire
   --  the installed version, and return the new number with Changed
   --  True. 0 if there is no room for it. The retired version is freed
   --  at once if no process runs it.

   function Update_In_Bank
     (ELF_Image  : in out Rose.Interfaces.Streams.Reader.Reader_Object'Class;
      Name       : String;
      Caps       : Rose.Capabilities.Capability_Array;
      Bank       : Rose.Capabilities.Capability;
      Changed    : out Boolean)
     return Rose.Objects.Capability_Identifier;
   --  As Update, with the new version's pages in a region reserved from
   --  Bank, the cap of a Storage.Bank interface, rather than in exec's
   --  own region, so that they are charged to Bank (#2076). Exec keeps
   --  the caps of the operations it needs, and the caller keeps Bank.
   --  The program is registered with Bank, and retired if Bank is
   --  destroyed (Check_Processes). 0, and nothing is installed, if Bank
   --  won't give the pages, or the program can't be registered with it.

   function Retire (Name : String) return Boolean;
   --  Retire the program installed as Name, with no version to replace
   --  it (#2075): its launch caps launch nothing from then on, and it is
   --  freed at once if no process runs it. False if no program is
   --  installed as Name. A later Install or Update of Name is a new
   --  program.

   function Newest
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Capability_Identifier;
   --  The newest version of program Id: Id itself, or, if Update retired
   --  it, the version that replaced it, and so on (#902). A retired
   --  version's pages are kept while its processes run, and its launch
   --  caps launch the newest version. 0 if there is no program Id.

   function Is_Retired
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  Program Id is installed and retired. The newest version of a
   --  program is retired only if Retire retired it: then its launch caps
   --  launch nothing.

   function Replaced
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Capability_Identifier;
   --  The version that program Id replaced when Update installed it, or
   --  0 if it replaced none.

   function Image_Region
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;
   --  The Region_Access of a region of the pages of program Id's ELF
   --  image, which elf maps, and can't release (#403). The region is
   --  made the first time, and kept: the store has room for a limited
   --  number of regions.

   Max_Name_Length : constant := 64;
   --  The longest name a program can have. Install and Update refuse a
   --  longer one, rather than cut it, since programs are found by name
   --  (#2075). Packages names a program with its layer, its package, its
   --  major and its version (ADR 0077, section 2).

   procedure Get_Program_Name
     (Id   : Rose.Objects.Capability_Identifier;
      Name : out String;
      Last : out Natural);
   --  The name program Id was installed with, or nothing if there is
   --  none.

   function Install_Caps
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability_Array;
   --  The caps that program Id was installed with, which every process
   --  of it starts with. A version's caps are deleted once it is freed,
   --  since nothing launches it then (#1538).

   procedure Get_Metadata
     (Id     : Rose.Objects.Capability_Identifier;
      Result : out String;
      Last   : out Natural);
   --  The contents of the .rose_command section of program Id (ADR 0002),
   --  or nothing if it has none.

   --  The processes that run each program (#875). Every process that
   --  exec launches is registered with its own bank (ADR 0015) as a
   --  Storage.Dependent, so the store signals exec when it ends. Once no
   --  process runs a retired version, its image is freed: its subregion
   --  is released, its pages are written with zeroes, which take no
   --  space in the store, and its range of the region is used again.
   --  A version that one of its processes couldn't be registered for is
   --  never freed, since exec can't tell when that process ends.

   procedure Set_Signal (Signal : Rose.Capabilities.Capability);
   --  The signal cap that each registration raises when its bank is
   --  destroyed.

   procedure Add_Process
     (Id   : Rose.Objects.Capability_Identifier;
      Bank : Rose.Capabilities.Capability);
   --  A process of program Id is about to start, whose own bank is Bank,
   --  or null if it has none. Register it, and keep Bank.

   procedure Check_Bank (Id : Rose.Objects.Capability_Identifier);
   --  If program Id's pages are in a bank that has been destroyed,
   --  retire it now, as Check_Processes would: a launch can reach exec
   --  before the bank's signal does (#2076).

   procedure Check_Processes;
   --  The signal: forget the processes whose banks have been destroyed,
   --  retire each program whose pages were reserved from a bank that
   --  has been destroyed (#2076), and free each retired version that no
   --  process runs.

   procedure Register_Again;
   --  Exec has been restored. Registrations aren't saved in a
   --  checkpoint, so register each process, and each program whose
   --  pages are in a bank, again, forget the processes whose banks have
   --  gone, retire the programs whose banks have gone, and free what no
   --  process runs.

end Exec.Library;
