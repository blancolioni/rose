with Ada.Containers.Vectors;

procedure Rose.Core.Sort
  (Key        : Rose.Core.Sort_Streams.T.Field;
   Input      : in out Rose.Core.Sort_Streams.T.Cursor;
   Output     : in out Rose.Core.Sort_Streams.T.Writer;
   Descending : Boolean := False)
is
   package T renames Rose.Core.Sort_Streams.T;
   use type T.Value;

   --  Ada's Generic_Sorting needn't be stable, so each record keeps its
   --  position, which decides between equal keys.

   type Entry_Type is
      record
         Position : Positive;
         Item     : T.Element_Type;
      end record;

   function Before (Left, Right : Entry_Type) return Boolean
   is (if T.Get (Left.Item, Key) = T.Get (Right.Item, Key)
       then Left.Position < Right.Position
       else (T.Get (Left.Item, Key) < T.Get (Right.Item, Key))
              /= Descending);

   package Entry_Vectors is
     new Ada.Containers.Vectors (Positive, Entry_Type);
   package Sorting is new Entry_Vectors.Generic_Sorting (Before);

   Items : Entry_Vectors.Vector;
begin
   while Input.Has_Element loop
      Items.Append ((Natural (Items.Length) + 1, Input.Element));
      Input.Next;
   end loop;

   Sorting.Sort (Items);

   for Each of Items loop
      Output.Put (Each.Item);
   end loop;
end Rose.Core.Sort;
