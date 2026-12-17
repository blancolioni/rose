with Ada.Containers.Vectors;

with Rose.UI.Css;
with Rose.UI.Documents;
with Rose.UI.Styles;

package Rose.UI.Cascade is

   --  The cascade (ADR 0066, section 3, #1672): which rules match an
   --  element, and the element's computed style from them.
   --
   --  The subset has only the descendant and child combinators, so whether
   --  a selector matches an element depends only on the element and its
   --  ancestors. A change to an element's classes, id or state changes the
   --  styles of that element and its descendants, and no others.

   package State_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.UI.Css.Pseudo_Class_Set, Rose.UI.Css."=");

   subtype State_List is State_Vectors.Vector;
   --  Each node's states, :hover and the rest, at the index of its Node_Id.

   function Matches
     (Doc     : Rose.UI.Documents.Document;
      States  : State_List;
      Match   : Rose.UI.Css.Selector;
      Node    : Rose.UI.Documents.Node_Id)
      return Boolean;
   --  True if Match matches the element Node.

   function Compute
     (Doc          : Rose.UI.Documents.Document;
      States       : State_List;
      Defaults     : Rose.UI.Css.Stylesheet;
      Author       : Rose.UI.Css.Stylesheet;
      Inline       : Rose.UI.Css.Declaration_List;
      Node         : Rose.UI.Documents.Node_Id;
      Parent_Style : Rose.UI.Styles.Computed_Style)
      return Rose.UI.Styles.Computed_Style;
   --  The computed style of the element Node, whose parent's is
   --  Parent_Style (Initial for the root). The declarations that apply
   --  are, lowest first: the matching rules of Defaults, then the hidden
   --  attribute, as display: none, then the matching rules of Author,
   --  then Inline, the element's style attribute. Within Defaults and
   --  within Author, a rule of higher specificity wins, and of the same
   --  specificity, the later one.

end Rose.UI.Cascade;
