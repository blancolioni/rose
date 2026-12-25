--  Fat_Tree_Offset: the zone of fat_tree's --offset, a fixed offset from
--  UTC, as a Fat_Trees.Local_Time_Function (#2160).

with Read_Only_Trees;

package Fat_Tree_Offset is

   use type Read_Only_Trees.Time;

   Seconds : Read_Only_Trees.Time := 0;
   --  The zone's offset, in seconds east of UTC

   function Local_To_UTC
     (Local : Read_Only_Trees.Time)
      return Read_Only_Trees.Time
   is (Local - Seconds * 1_000_000_000);

end Fat_Tree_Offset;
