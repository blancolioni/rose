with Interfaces;
with System.Storage_Elements;

with Rose.Lists.Display;
with Rose.Moments;

private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;
private with Rose.Lists.Text;

package Rose.Lists.Renderers is

   --  A list of records written as text (ADR 0049), in one of its two
   --  forms: the display form, a table, for the console, or the canonical
   --  form, one JSON object to a line, for a command that reads text. A
   --  renderer reads the list's field table, and needs nothing compiled
   --  for the record. Petal renders with it, as its text adapter (ADR
   --  0013, section 5; #1217, #1969).
   --
   --  The list comes in pieces, as a stream's writes do, and the text is
   --  taken as it is made: a canonical line once its record is whole,
   --  and a table, which needs every row for its columns' widths, once
   --  the list ends. Bytes that aren't a list are text, and are taken as
   --  they are.

   type Renderer is tagged limited private;

   procedure Start
     (Item      : in out Renderer;
      Canonical : Boolean;
      Columns   : String := "";
      Defaults  : String := "";
      Now       : Interfaces.Integer_64 := Rose.Lists.Display.No_Now;
      Offset    : Rose.Moments.Offset_Function := null;
      Zone      : String := "");
   --  Start a list, in the canonical form if Canonical, or else as a
   --  table. Columns chooses the table's columns (#1403): the names of
   --  the records' fields, separated by commas, in their order; a name
   --  that the records don't have is an error (Error). If Columns is "",
   --  they are Defaults, the record's default columns, leniently: a field
   --  that the records lack is passed over, and with none left, or
   --  Defaults "", every field is shown. The canonical form has every
   --  field. Now is the time that a table's times are shown against, as
   --  short as it allows, or No_Now, to show each with its date. A
   --  table's times are in the zone named Zone, whose offsets Offset
   --  gives, or in UTC if it is null (Rose.Lists.Display.Set_Zone,
   --  #2159). The canonical form is always UTC.

   procedure Write
     (Item  : in out Renderer;
      Bytes : System.Storage_Elements.Storage_Array);
   --  Add Bytes to the list.

   procedure Finish (Item : in out Renderer);
   --  End the list: its table, or the bytes left if they aren't a list,
   --  can then be taken.

   function Has_Output (Item : Renderer) return Boolean;
   --  There is text to take.

   function Take_Output (Item : in out Renderer) return String;
   --  The text made since it was last taken, which is then gone.

   function Error (Item : Renderer) return String;
   --  Why the list has no table, if the records lack a field that Columns
   --  names: the rest of the list is then dropped. Otherwise "".

private

   type Stage is (In_Header, In_Records, Not_A_List, Ended);
   --  Where the bytes written so far have got to: the list's header, its
   --  records, or bytes that turned out not to be a list, which are text.

   package Byte_Vectors is
     new Ada.Containers.Vectors
       (Positive, System.Storage_Elements.Storage_Element,
        System.Storage_Elements."=");

   type Renderer is tagged limited
      record
         Is_Canonical : Boolean := False;
         Current      : Stage := In_Header;
         Pending      : Byte_Vectors.Vector;
         --  The bytes written that aren't yet a whole header or record.
         Rows         : Rose.Lists.Display.Table;
         Columns_Text : Ada.Strings.Unbounded.Unbounded_String;
         Is_Lenient   : Boolean := False;
         --  The columns that the table shows, or "" for every field, and
         --  whether they are the record's defaults, whose missing fields
         --  are passed over.
         Lines        : Rose.Lists.Text.Text_Table;
         --  The field table that canonical lines are written from.
         Output       : Ada.Strings.Unbounded.Unbounded_String;
         Error_Text   : Ada.Strings.Unbounded.Unbounded_String;
      end record;

end Rose.Lists.Renderers;
