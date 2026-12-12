package Scheme_Forms is

   --  Where each form ends in what is typed at the scheme command's
   --  prompt (#1037). The command reads lines until the text it has
   --  ends outside every form: no list, vector, string, symbol in bars
   --  or block comment is still open, and no quote or datum comment is
   --  waiting for its datum. Then it evaluates the forms one at a time.
   --
   --  This only finds where a form ends. Raven reads it, and says what
   --  is wrong with it: a closing bracket that closes nothing is a form
   --  of its own here.

   type Scan_State is (Complete, Incomplete);

   procedure Next_Form
     (Text  : String;
      From  : Positive;
      First : out Positive;
      Last  : out Natural;
      State : out Scan_State);
   --  The first form in Text (From .. Text'Last) is Text (First .. Last),
   --  after the white space and comments before it, and State is
   --  Complete. If there are only white space and comments, Last is
   --  First - 1. If Text ends inside a form or a block comment, State
   --  is Incomplete, and First and Last mean nothing.

end Scheme_Forms;
