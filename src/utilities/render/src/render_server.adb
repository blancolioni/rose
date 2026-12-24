with Ada.Containers.Vectors;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;
with System.Storage_Elements;

with Rose.Clock;
with Rose.Local_Zone;
with Rose.Lists.Display;
with Rose.Lists.Schema;
with Rose.Lists.Text;
with Rose.Server;

with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Server;

package body Render_Server is

   use Ada.Streams;
   use System.Storage_Elements;

   package Writer_Server renames
     Rose.Interfaces.Streams.Releasable_Writer.Server;

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Storage_Element);

   type Stage is (In_Header, In_Records, Not_A_List, Ended);
   --  Where the bytes written so far have got to: the list's header, its
   --  records, or bytes that turned out not to be a list, which are
   --  written as they are.

   Context      : aliased Rose.Server.Server_Context;
   Is_Canonical : Boolean := False;
   Current      : Stage := In_Header;
   Pending      : Byte_Vectors.Vector;
   --  The bytes written that aren't yet a whole header or record.

   Rows         : Rose.Lists.Display.Table;
   Columns_Text : Ada.Strings.Unbounded.Unbounded_String;
   Is_Lenient   : Boolean := False;
   --  The columns that the table shows, or "" for every field, and
   --  whether they are the record's defaults, whose missing fields are
   --  passed over.
   Lines        : Rose.Lists.Text.Text_Table;
   --  The table that rows are shown in, or the field table that lines
   --  are written from.

   function Peek (Count : Storage_Count) return Storage_Array;
   --  The first Count bytes of Pending.

   function Take (Count : Storage_Count) return Storage_Array;
   --  The first Count bytes of Pending, which are removed from it.

   procedure Consume;
   --  Use what Pending holds: the header, once it is whole, and then each
   --  whole record.

   procedure Put_Raw (Bytes : Storage_Array);
   --  Write Bytes to standard output as they are.

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with null record;

   overriding function Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Writer_Interface));

   overriding function Resource_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Resource_Interface));

   overriding function Releasable_Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Context, Item));

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array);
   --  Add Buffer to the list, and write any canonical lines it ends.

   overriding procedure Release (Item : in out Writer_Object);
   --  End the list: write the table, or the bytes that are left if they
   --  aren't a list. The generated handler then detaches the writer.

   The_Writer : aliased Writer_Object;

   -------------
   -- Consume --
   -------------

   procedure Consume is
      Available : Storage_Count;
   begin
      loop
         Available := Storage_Count (Pending.Length);
         case Current is
            when In_Header =>
               exit when Available < Rose.Lists.Schema.Header_Prefix;
               declare
                  Length : Storage_Count;
               begin
                  Length :=
                    Rose.Lists.Schema.Header_Length
                      (Peek (Rose.Lists.Schema.Header_Prefix));
                  exit when Available < Length;
                  declare
                     Header : constant Storage_Array := Take (Length);
                  begin
                     if Is_Canonical then
                        Lines :=
                          Rose.Lists.Text.To_Table
                            (Header (Header'First
                                     + Rose.Lists.Schema.Header_Prefix
                                     .. Header'Last));
                     else
                        Rows.Start
                          (Header,
                           Ada.Strings.Unbounded.To_String (Columns_Text),
                           Is_Lenient);
                     end if;
                  end;
                  Current := In_Records;
               exception
                  when Rose.Lists.Format_Error =>
                     Current := Not_A_List;

                  --  A column that the records don't have: there is no
                  --  table to show, and the rest of the list is dropped.

                  when E : Rose.Lists.Display.Column_Error =>
                     Ada.Text_IO.Put_Line
                       ("render: " & Ada.Exceptions.Exception_Message (E));
                     Ada.Text_IO.Flush;
                     Current := Ended;
               end;

            when In_Records =>
               exit when Available < 4;
               declare
                  Length : Storage_Count;
               begin
                  Length := Rose.Lists.Schema.Record_Length (Peek (4));
                  exit when Available < Length;
                  declare
                     Item : constant Storage_Array := Take (Length);
                  begin
                     if Is_Canonical then
                        Ada.Text_IO.Put_Line
                          (Rose.Lists.Text.Image (Lines, Item));
                     else
                        Rows.Add (Item);
                     end if;
                  end;
               exception
                  when Rose.Lists.Format_Error =>
                     Current := Not_A_List;
               end;

            when Not_A_List =>
               Put_Raw (Take (Available));
               exit;

            when Ended =>
               Pending.Clear;
               exit;
         end case;
      end loop;
   end Consume;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Canonical : Boolean;
      Columns   : String;
      Defaults  : String;
      Input     : out Rose.Capabilities.Capability)
   is
   begin
      Is_Canonical := Canonical;
      Is_Lenient := Columns = "";
      Columns_Text := Ada.Strings.Unbounded.To_Unbounded_String
        (if Is_Lenient then Defaults else Columns);

      --  A table's times are as short as the clock allows: without a
      --  clock, or with one that is a guess, the table has no Now, and
      --  shows each time with its date (#1403). The generated main has
      --  opened the clock, if petal gave one (#1455).

      if not Canonical and then Rose.Clock.Is_Open then
         begin
            if Rose.Clock.Realtime_Is_Trusted then
               Rows.Set_Now (Interfaces.Integer_64 (Rose.Clock.Realtime));
            end if;
         exception
            when Program_Error =>
               null;
         end;
      end if;

      --  A table's times are in the zone of the Time.Zone_Service role,
      --  which petal gives as the user's, and the canonical form's are
      --  UTC (ADR 0079, section 7; #2159).

      if not Canonical and then Rose.Local_Zone.Is_Open then
         Rows.Set_Zone (Rose.Local_Zone.Offset'Access, Rose.Local_Zone.Name);
      end if;

      Writer_Server.Attach (Context, The_Writer'Access);
      Input := The_Writer.Releasable_Writer_Cap;
   end Create_Server;

   ----------
   -- Peek --
   ----------

   function Peek (Count : Storage_Count) return Storage_Array is
      Result : Storage_Array (1 .. Count);
   begin
      for I in Result'Range loop
         Result (I) := Pending (Positive (I));
      end loop;
      return Result;
   end Peek;

   -------------
   -- Put_Raw --
   -------------

   procedure Put_Raw (Bytes : Storage_Array) is
      Text : String (1 .. Bytes'Length);
   begin
      for I in Text'Range loop
         Text (I) :=
           Character'Val (Bytes (Bytes'First + Storage_Offset (I) - 1));
      end loop;
      Ada.Text_IO.Put (Text);
      Ada.Text_IO.Flush;
   end Put_Raw;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Writer_Object) is
      pragma Unreferenced (Item);
   begin
      case Current is
         when In_Header | Not_A_List =>
            Put_Raw (Take (Storage_Count (Pending.Length)));
         when In_Records =>
            if not Is_Canonical then
               for Index in 1 .. Rows.Line_Count loop
                  Ada.Text_IO.Put_Line (Rows.Line (Index));
               end loop;
            end if;
            Pending.Clear;
         when Ended =>
            null;
      end case;
      Ada.Text_IO.Flush;
      Current := Ended;
   end Release;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------
   -- Take --
   ----------

   function Take (Count : Storage_Count) return Storage_Array is
      Result : constant Storage_Array := Peek (Count);
   begin
      Pending.Delete_First (Ada.Containers.Count_Type (Count));
      return Result;
   end Take;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      for Byte of Buffer loop
         Pending.Append (Storage_Element (Byte));
      end loop;
      Consume;
   end Write;

end Render_Server;
