with System.Storage_Elements;

package body Rose.File_Streams is

   type Provider_Access is access all File_Provider'Class;

   Current : Provider_Access := null;

   type File_State is
      record
         Open     : Boolean := False;
         Released : Boolean := False;
         Commit   : Boolean := False;
         Mode     : File_Mode := Read_File;
      end record;

   Files : array (File_Stream) of File_State;

   ---------------------
   -- Commit_On_Close --
   ---------------------

   procedure Commit_On_Close (Stream : System.Address) is
      Index : constant System.Storage_Elements.Integer_Address :=
        System.Storage_Elements.To_Integer (Stream);
   begin
      if Index in First_File_Stream .. Last_File_Stream
        and then Files (Integer (Index)).Open
      then
         Files (Integer (Index)).Commit := True;
      end if;
   end Commit_On_Close;

   ------------------
   -- Has_Provider --
   ------------------

   function Has_Provider return Boolean is
   begin
      return Current /= null;
   end Has_Provider;

   -------------
   -- Is_Open --
   -------------

   function Is_Open (File : File_Stream) return Boolean is
   begin
      return Files (File).Open;
   end Is_Open;

   -----------------
   -- Is_Released --
   -----------------

   function Is_Released (File : File_Stream) return Boolean is
   begin
      return Files (File).Released;
   end Is_Released;

   ----------
   -- Mode --
   ----------

   function Mode (File : File_Stream) return File_Mode is
   begin
      return Files (File).Mode;
   end Mode;

   --------------
   -- Provider --
   --------------

   function Provider return not null access File_Provider'Class is
   begin
      return Current;
   end Provider;

   -----------------
   -- Release_All --
   -----------------

   procedure Release_All is
      Committed : Boolean;
   begin
      for File in Files'Range loop
         if Files (File).Open and then not Files (File).Released then
            Files (File).Released := True;
            Files (File).Commit := False;
            if Current /= null then
               Current.Close (File, Commit => False, Committed => Committed);
            end if;
         end if;
      end loop;
   end Release_All;

   ----------------
   -- Set_Closed --
   ----------------

   procedure Set_Closed (File : File_Stream) is
   begin
      Files (File) := (others => <>);
   end Set_Closed;

   --------------
   -- Set_Mode --
   --------------

   procedure Set_Mode (File : File_Stream; Mode : File_Mode) is
   begin
      Files (File).Mode := Mode;
   end Set_Mode;

   --------------
   -- Set_Open --
   --------------

   procedure Set_Open (File : File_Stream; Mode : File_Mode) is
   begin
      Files (File) :=
        (Open => True, Released => False, Commit => False, Mode => Mode);
   end Set_Open;

   ------------------
   -- Set_Provider --
   ------------------

   procedure Set_Provider
     (Provider : not null access File_Provider'Class)
   is
   begin
      Current := Provider_Access (Provider);
   end Set_Provider;

   -----------------
   -- Take_Commit --
   -----------------

   function Take_Commit (File : File_Stream) return Boolean is
      Commit : constant Boolean := Files (File).Commit;
   begin
      Files (File).Commit := False;
      return Commit;
   end Take_Commit;

end Rose.File_Streams;
