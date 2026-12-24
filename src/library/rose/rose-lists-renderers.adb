with Ada.Containers;
with Ada.Exceptions;

with Rose.Lists.Schema;

package body Rose.Lists.Renderers is

   use Ada.Strings.Unbounded;
   use System.Storage_Elements;

   LF : constant Character := Character'Val (10);

   procedure Consume (Item : in out Renderer);
   --  Use what Pending holds: the header, once it is whole, and then each
   --  whole record.

   function Peek
     (Item  : Renderer;
      Count : Storage_Count)
      return Storage_Array;
   --  The first Count bytes of Pending.

   procedure Put_Raw
     (Item  : in out Renderer;
      Bytes : Storage_Array);
   --  Add Bytes to the output as they are.

   function Take
     (Item  : in out Renderer;
      Count : Storage_Count)
      return Storage_Array;
   --  The first Count bytes of Pending, which are removed from it.

   -------------
   -- Consume --
   -------------

   procedure Consume (Item : in out Renderer) is
      Available : Storage_Count;
   begin
      loop
         Available := Storage_Count (Item.Pending.Length);
         case Item.Current is
            when In_Header =>
               exit when Available < Rose.Lists.Schema.Header_Prefix;
               declare
                  Length : Storage_Count;
               begin
                  Length :=
                    Rose.Lists.Schema.Header_Length
                      (Peek (Item, Rose.Lists.Schema.Header_Prefix));
                  exit when Available < Length;
                  declare
                     Header : constant Storage_Array := Take (Item, Length);
                  begin
                     if Item.Is_Canonical then
                        Item.Lines :=
                          Rose.Lists.Text.To_Table
                            (Header (Header'First
                                     + Rose.Lists.Schema.Header_Prefix
                                     .. Header'Last));
                     else
                        Item.Rows.Start
                          (Header, To_String (Item.Columns_Text),
                           Item.Is_Lenient);
                     end if;
                  end;
                  Item.Current := In_Records;
               exception
                  when Rose.Lists.Format_Error =>
                     Item.Current := Not_A_List;

                  --  A column that the records don't have: there is no
                  --  table to show, and the rest of the list is dropped.

                  when E : Rose.Lists.Display.Column_Error =>
                     Item.Error_Text :=
                       To_Unbounded_String
                         (Ada.Exceptions.Exception_Message (E));
                     Item.Current := Ended;
               end;

            when In_Records =>
               exit when Available < 4;
               declare
                  Length : Storage_Count;
               begin
                  Length := Rose.Lists.Schema.Record_Length (Peek (Item, 4));
                  exit when Available < Length;
                  declare
                     Element : constant Storage_Array := Take (Item, Length);
                  begin
                     if Item.Is_Canonical then
                        Append
                          (Item.Output,
                           Rose.Lists.Text.Image (Item.Lines, Element) & LF);
                     else
                        Item.Rows.Add (Element);
                     end if;
                  end;
               exception
                  when Rose.Lists.Format_Error =>
                     Item.Current := Not_A_List;
               end;

            when Not_A_List =>
               Put_Raw (Item, Take (Item, Available));
               exit;

            when Ended =>
               Item.Pending.Clear;
               exit;
         end case;
      end loop;
   end Consume;

   -----------
   -- Error --
   -----------

   function Error (Item : Renderer) return String is
   begin
      return To_String (Item.Error_Text);
   end Error;

   ------------
   -- Finish --
   ------------

   procedure Finish (Item : in out Renderer) is
   begin
      case Item.Current is
         when In_Header | Not_A_List =>
            Put_Raw
              (Item, Take (Item, Storage_Count (Item.Pending.Length)));
         when In_Records =>
            if not Item.Is_Canonical then
               for Index in 1 .. Item.Rows.Line_Count loop
                  Append (Item.Output, Item.Rows.Line (Index) & LF);
               end loop;
            end if;
            Item.Pending.Clear;
         when Ended =>
            null;
      end case;
      Item.Current := Ended;
   end Finish;

   ----------------
   -- Has_Output --
   ----------------

   function Has_Output (Item : Renderer) return Boolean is
   begin
      return Length (Item.Output) > 0;
   end Has_Output;

   ----------
   -- Peek --
   ----------

   function Peek
     (Item  : Renderer;
      Count : Storage_Count)
      return Storage_Array
   is
      Result : Storage_Array (1 .. Count);
   begin
      for I in Result'Range loop
         Result (I) := Item.Pending (Positive (I));
      end loop;
      return Result;
   end Peek;

   -------------
   -- Put_Raw --
   -------------

   procedure Put_Raw
     (Item  : in out Renderer;
      Bytes : Storage_Array)
   is
      Text : String (1 .. Bytes'Length);
   begin
      for I in Text'Range loop
         Text (I) :=
           Character'Val (Bytes (Bytes'First + Storage_Offset (I) - 1));
      end loop;
      Append (Item.Output, Text);
   end Put_Raw;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item      : in out Renderer;
      Canonical : Boolean;
      Columns   : String := "";
      Defaults  : String := "";
      Now       : Interfaces.Integer_64 := Rose.Lists.Display.No_Now;
      Offset    : Rose.Moments.Offset_Function := null;
      Zone      : String := "")
   is
      Fresh_Rows  : Rose.Lists.Display.Table;
      Fresh_Lines : Rose.Lists.Text.Text_Table;
   begin
      Item.Is_Canonical := Canonical;
      Item.Current := In_Header;
      Item.Pending.Clear;
      Item.Rows := Fresh_Rows;
      Item.Lines := Fresh_Lines;
      Item.Is_Lenient := Columns = "";
      Item.Columns_Text :=
        To_Unbounded_String (if Item.Is_Lenient then Defaults else Columns);
      Item.Output := Null_Unbounded_String;
      Item.Error_Text := Null_Unbounded_String;
      if not Canonical then
         Item.Rows.Set_Now (Now);
         Item.Rows.Set_Zone (Offset, Zone);
      end if;
   end Start;

   ----------
   -- Take --
   ----------

   function Take
     (Item  : in out Renderer;
      Count : Storage_Count)
      return Storage_Array
   is
      Result : constant Storage_Array := Peek (Item, Count);
   begin
      Item.Pending.Delete_First (Ada.Containers.Count_Type (Count));
      return Result;
   end Take;

   -----------------
   -- Take_Output --
   -----------------

   function Take_Output (Item : in out Renderer) return String is
      Result : constant String := To_String (Item.Output);
   begin
      Item.Output := Null_Unbounded_String;
      return Result;
   end Take_Output;

   -----------
   -- Write --
   -----------

   procedure Write
     (Item  : in out Renderer;
      Bytes : Storage_Array)
   is
   begin
      for Byte of Bytes loop
         Item.Pending.Append (Byte);
      end loop;
      Consume (Item);
   end Write;

end Rose.Lists.Renderers;
