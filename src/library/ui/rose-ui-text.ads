package Rose.UI.Text is

   --  UTF-8, as pages and stylesheets are written (ADR 0066, section 2).

   type Code_Point is range 0 .. 16#10_FFFF#;

   function Is_Valid_Code_Point (Code : Natural) return Boolean
   is (Code in 1 .. 16#10_FFFF#
       and then Code not in 16#D800# .. 16#DFFF#);
   --  True if Code is a character that a page may hold: not NUL, nor a
   --  surrogate, nor past Unicode's last.

   function Encode (Code : Code_Point) return String;
   --  Code as UTF-8.

   function First_Invalid (Text : String) return Natural;
   --  The index of the first byte of Text that doesn't start or continue a
   --  well-formed UTF-8 character, or 0 if all of Text is well-formed.
   --  Overlong forms, surrogates and code points past 16#10FFFF# are not
   --  well-formed.

end Rose.UI.Text;
