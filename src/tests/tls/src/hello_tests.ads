procedure Hello_Tests (Directory : String);
--  Check Rose.TLS.Hello (#1864): the ClientHello against one built from
--  RFC 8446's structures, RFC 8448's ServerHello and HelloRetryRequest
--  from rfc8448.txt and rfc8448-5.txt in Directory, and ServerHellos and
--  HelloRetryRequests made wrong one way each.
