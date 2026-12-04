with Ada.Streams;
with System.Storage_Elements;

with Rose.Command_Line;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Writer;

procedure Rose.Core.Copy
  (Source : in out Rose.Interfaces.Streams.Reader.Reader_Object'Class;
   Target : in out Rose.Interfaces.Files.Transactional_Writable_File
                     .Transactional_Writable_File_Object'Class)
is
   use System.Storage_Elements;
   use type Ada.Streams.Stream_Element_Offset;
   Buffer : Ada.Streams.Stream_Element_Array (1 .. 4096);
   Last   : Ada.Streams.Stream_Element_Offset;
   Writer : Rose.Interfaces.Streams.Releasable_Writer
     .Releasable_Writer_Object'Class :=
     Target.Rewrite;
   --  The copy replaces the target's contents (ADR 0009, section 4).
begin

   --  Source is a reader that petal opened on the named file, and
   --  releases when the copy ends (#395), so copy only reads (#1385).
   --  Target is a version, which petal releases when the copy ends. It
   --  changes only when it is committed (ADR 0026).

   loop
      Source.Read (Buffer, Last);
      exit when Last < Buffer'First;
      begin
         Writer.Write (Buffer (Buffer'First .. Last));
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>

            --  A write past the largest file fails, and writes nothing
            --  (#754). Failing the launch call comes before anything is
            --  committed (#802).

            raise Rose.Command_Line.Command_Failed
              with "the target cannot hold more than"
              & Storage_Count'Image (Target.Size) & " bytes";
      end;
   end loop;
   Writer.Release;
   Target.Commit;
end Rose.Core.Copy;
