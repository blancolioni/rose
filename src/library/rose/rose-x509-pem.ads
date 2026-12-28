package Rose.X509.PEM
  with Pure, SPARK_Mode
is

   --  Reading certificates from PEM text (RFC 7468), as the root bundle
   --  (#1866, ADR 0071) holds them: each between a line
   --  -----BEGIN CERTIFICATE----- and a line -----END CERTIFICATE-----, in
   --  base 64. Text between them, such as the name of each root, and
   --  blocks with other labels are skipped. Within a block, spaces, tabs
   --  and line ends are skipped; anything else that isn't base 64 is an
   --  error, as is padding anywhere but at the end, or padding bits that
   --  aren't zero.

   type Status is (Found, End_Of_Text, Bad_Base64, Too_Large, Unterminated);
   --  Found: a certificate's bytes were decoded. End_Of_Text: there are no
   --  more blocks. Bad_Base64: a block that isn't valid base 64. Too_Large:
   --  a block with more bytes than fit, even if it has other faults after
   --  the bytes that don't. Unterminated: a block without its END line,
   --  which another BEGIN line or the end of the text ends (#2343).

   function Fits (Text : Storage_Array) return Boolean
   is (Text'First > 0 and then Text'Last < Rose.DER.Max_Offset);

   procedure Next_Certificate
     (Text   : Storage_Array;
      Next   : in out Storage_Offset;
      Into   : out Storage_Array;
      Last   : out Storage_Offset;
      Result : out Status)
     with Pre  => Fits (Text)
                    and then Into'First > 0
                    and then Into'First <= Into'Last
                    and then Into'Last < Rose.DER.Max_Offset
                    and then Next >= Text'First
                    and then Next <= Text'Last + 1,
          Post => Next >= Text'First
                    and then Next <= Text'Last + 1
                    and then Last >= Into'First - 1
                    and then Last <= Into'Last
                    and then (if Result /= Found
                              then Last = Into'First - 1);
   --  Decode the bytes of the next certificate in Text, starting at Next,
   --  into Into (Into'First .. Last), and move Next past its END line.
   --  After a block that isn't Found, Next is still past it, if it has an
   --  END line, so that the blocks after it can be read. Unterminated
   --  leaves Next at the BEGIN line that ended the block, so that its
   --  block is read next, or at Text'Last + 1, as End_Of_Text does. Into's
   --  bytes are a certificate only if Decode says so.

end Rose.X509.PEM;
