--  The fixed_random command (#2228): a fixed generator for tests, which
--  completes with its Entropy.Random and then serves it, in
--  Fixed_Random_Server.

with Fixed_Random_Server;

procedure Rose.Core.Fixed_Random
  (Generator : out Rose.Capabilities.Capability)
is
begin
   Generator := Fixed_Random_Server.Create_Server;
end Rose.Core.Fixed_Random;
