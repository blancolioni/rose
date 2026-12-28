with Rose.Capabilities.Layout;

--  Account caps (ADR 0081, section 5; #2365): read, release, charge the
--  caller to, and stop charging it to an account. Their endpoints are in
--  Rose.Account_Readings, and their payload is the account's reference,
--  so a cap to an account that has been released, or from before a
--  restore, fails with Invalid_Object.

package Rose.Kernel.Capabilities.Account is

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

end Rose.Kernel.Capabilities.Account;
