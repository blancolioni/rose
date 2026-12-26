package Rose.X509.Paths is

   --  Validating a server's certificate chain for one host (#1862, ADR
   --  0071, section 7): a subset of RFC 5280's path validation.
   --
   --  The chain is the certificates the server sent, its own first. From
   --  it, Validate looks for an issuer whose subject is the certificate's
   --  issuer, byte for byte, and whose key identifier, if both have one,
   --  is the one the certificate names: first among the trust anchors,
   --  then among the other certificates sent, in any order, trying each
   --  until a path ends at an anchor. The anchors are PEM text, as the
   --  https scheme is given them (ADR 0071, section 3): a bundle, or one
   --  certificate to pin.
   --
   --  On every certificate of the path, the anchor's included:
   --
   --  - Now is within its validity;
   --  - it has no critical extension that Rose.X509 doesn't read, and no
   --    name or policy constraints, which aren't applied;
   --  - its signature verifies with its issuer's key, except an anchor's,
   --    which is trusted as it is.
   --
   --  On each certificate that signs another: basicConstraints with CA
   --  set, keyCertSign if it has a keyUsage, serverAuth or any if it has
   --  an extendedKeyUsage, and no more certificates below it, the
   --  server's own aside, than its path length allows. On the server's:
   --  digitalSignature if it has a keyUsage, serverAuth or any if it has
   --  an extendedKeyUsage, and a DNS name that matches the host
   --  (Rose.X509.Names). There is no revocation checking.

   pragma Pure;

   Max_Chain : constant := 10;
   --  The most certificates a server may send.

   Max_Path : constant := 8;
   --  The most certificates in a path, the server's and the anchor's
   --  included.

   Max_Signatures : constant := 32;
   --  The most signatures Validate checks while it looks for a path, so
   --  that a chain made to have many paths can't make it work for long.

   Max_Anchor_Length : constant := 16_384;
   --  The longest anchor certificate, in bytes; a longer one is skipped.

   type Slices is array (Positive range <>) of Slice;

   type Failure is
     (None,
      Untrusted_Clock,
      Malformed,
      Unknown_Issuer,
      Expired,
      Not_Yet_Valid,
      Bad_Signature,
      Unsupported_Algorithm,
      Not_A_CA,
      Path_Too_Long,
      Not_For_Servers,
      Unknown_Critical,
      Unsupported_Constraint,
      Name_Mismatch);
   --  Untrusted_Clock: the clock is a guess, so no certificate's validity
   --  can be checked (ADR 0071, section 5). Malformed: a certificate sent
   --  doesn't decode. Unknown_Issuer: no issuer was found. Bad_Signature:
   --  the only issuers found didn't sign it. Unsupported_Algorithm: an
   --  algorithm or key that Rose.X509 doesn't know. Not_A_CA: an issuer
   --  that may not sign certificates. Path_Too_Long: more certificates
   --  than Max_Chain or Max_Path, more than a path length allows, or more
   --  signatures to check than Max_Signatures. Not_For_Servers: a key
   --  usage or extended key usage that doesn't allow a TLS server.
   --  Unknown_Critical and Unsupported_Constraint: as Rose.X509 reports
   --  them. Name_Mismatch: the server's certificate doesn't name the host.

   type Outcome is
      record
         Reason    : Failure := None;
         Position  : Natural := 0;
         By_Anchor : Boolean := False;
      end record;
   --  Why the chain was refused, if it was. Position is the place in the
   --  chain of the certificate it is about, 1 for the server's, or 0 if
   --  it is about none or an anchor; By_Anchor is True if it is about an
   --  anchor.

   function Is_Valid (Item : Outcome) return Boolean
   is (Item.Reason = None);

   procedure Validate
     (Data    : Storage_Array;
      Chain   : Slices;
      Anchors : Storage_Array;
      Host    : String;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean;
      Result  : out Outcome)
     with Pre => Is_Within (Data)
                   and then Anchors'First > 0
                   and then Anchors'Last < Rose.DER.Max_Offset
                   and then Host'Last < Integer'Last;
   --  Validate the certificates Chain, each the bytes of Data that its
   --  slice names, the server's first, for Host at the time Now, against
   --  the trust anchors in the PEM text Anchors. Trusted is False if the
   --  clock is a guess (Time.Clock.Realtime_Is_Trusted).

end Rose.X509.Paths;
