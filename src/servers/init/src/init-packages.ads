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

end Init.Packages;
