package Rose.Version is

   pragma Pure (Rose.Version);

   Version_Major   : constant := 0;
   Version_Minor   : constant := 5;
   Version_Release : constant := 1;

   Version_String  : constant String := "0.5.1-dev";
   Version_Name    : constant String := "max";

   Full_Name       : constant String :=
     "Rose Version " & Version_String & " (" & Version_Name & ")";

end Rose.Version;
