--  The boot disk's restore server (#373).  It restores the last
--  checkpoint, and has no installer: if there is nothing to restore, or
--  the checkpoint can't be restored, it says so, and init stops.  A
--  checkpoint that can't be restored is still on the disk, so it doesn't
--  say that there is no system (#1924).

with Rose.Words;

with Rose.Console_IO;

with Restore.Start;

procedure Restore.Driver is
   use type Rose.Words.Word_64;
   Checkpoint : Rose.Words.Word_64;
   Restored   : Boolean := False;
begin
   Restore.Start.Get_Caps;
   Restore.Start.Delete_Cap_Set;
   Restore.Start.Prepare (Checkpoint);
   Restore.Start.Add_Storage;

   if Checkpoint /= 0 then
      Restore.Start.Restore_Checkpoint (Checkpoint, Restored);
   end if;

   if Checkpoint = 0 then
      Rose.Console_IO.Put_Line ("restore: no system on this disk");
   end if;

   Restore.Start.Finish
     (Restored => Restored,
      Failed   => Checkpoint /= 0 and then not Restored);
end Restore.Driver;
