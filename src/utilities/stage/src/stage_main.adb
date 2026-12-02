with Rose.Core.Stage_Metadata;
pragma Unreferenced (Rose.Core.Stage_Metadata);

with Stage_Runner;

procedure Stage_Main is
   --  Stage's main is its own, not the IDL compiler's: the generated main
   --  receives one launch call and replies when the command ends, and
   --  stage replies to its first call at once, and to a second one when
   --  the command it runs has ended (ADR 0055, section 2). Its IDL gives
   --  it its metadata, which the command registry needs to find it.
begin
   Stage_Runner.Run;
end Stage_Main;
