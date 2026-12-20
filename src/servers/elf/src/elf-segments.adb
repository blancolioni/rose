package body Elf.Segments
  with SPARK_Mode
is

   use type Rose.Formats.ELF.Program_Header_Type;

   --------------
   -- Describe --
   --------------

   procedure Describe
     (Entries    : Entry_Array;
      Image_Size : Rose.Words.Word_64;
      Limit      : Rose.Words.Word_64;
      List       : out Segment_List;
      Success    : out Boolean)
   is
   begin
      List := (Count => 0, Items => (others => (others => <>)));
      Success := False;

      for I in Entries'Range loop
         pragma Loop_Invariant (List.Count <= I - Entries'First);
         pragma Loop_Invariant (Valid (List, Image_Size, Limit));

         if Entries (I).Segment_Type = Rose.Formats.ELF.PT_LOAD then
            if not Valid_Entry (Entries (I), Image_Size, Limit) then
               return;
            end if;

            declare
               Item : constant Segment := To_Segment (Entries (I));
            begin
               pragma Assert (Valid (Item, Image_Size, Limit));

               for J in 1 .. List.Count loop
                  pragma Loop_Invariant
                    (for all K in 1 .. J - 1 =>
                       Disjoint (List.Items (K), Item));
                  pragma Loop_Invariant (Valid (List, Image_Size, Limit));

                  if not Disjoint (List.Items (J), Item) then
                     return;
                  end if;
               end loop;

               pragma Assert
                 (for all K in 1 .. List.Count =>
                    Disjoint (List.Items (K), Item));

               List.Count := List.Count + 1;
               List.Items (List.Count) := Item;

               pragma Assert
                 (for all J in 1 .. List.Count - 1 =>
                    (for all I in 1 .. J - 1 =>
                       Disjoint (List.Items (I), List.Items (J))));
               pragma Assert
                 (for all I in 1 .. List.Count - 1 =>
                    Disjoint (List.Items (I), List.Items (List.Count)));
               pragma Assert (Valid (List, Image_Size, Limit));
            end;
         end if;
      end loop;

      pragma Assert (Valid (List, Image_Size, Limit));
      Success := True;
   end Describe;

end Elf.Segments;
