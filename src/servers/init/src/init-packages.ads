with Rose.Capabilities;

package Init.Packages is

   --  The packages server's system layer, as init uses it during the
   --  install (ADR 0077, section 8; #2079).

   function Install
     (Packages : Rose.Capabilities.Capability;
      Archive  : Rose.Capabilities.Capability)
      return Boolean;
   --  Install the package whose archive's Files.File interface is
   --  Archive in the layer whose Packages.Maintenance is Packages, and
   --  say whether it was installed. Init's cap to Archive is deleted, and
   --  so is the cap for the operation, so that only Packages stays. It
   --  binds the one operation, rather than opening a client, which would
   --  make a cap for each.

   function Library
     (Packages    : Rose.Capabilities.Capability;
      Name, Major : String)
      return Rose.Capabilities.Capability;
   --  The Directory of the library of the package Name in Major, from
   --  the layer whose Packages.Maintenance is Packages, or the null cap
   --  if the layer hasn't it: the test install's package,
   --  Rose.Core.Tests, for the self tests (#2336). The caller deletes
   --  it. It binds the one operation, as Install does.

end Init.Packages;
