with Z_Machine.Memory;

package Z_Machine.Objects is

   --  The version 3 object tree (standard, section 12): at most 255
   --  objects, each with 32 attributes, a parent, a sibling, a child and
   --  a property table. Object 0 is "nothing": it has no relations and no
   --  attributes, and changing it does nothing.

   subtype Object_Number is Natural range 0 .. 255;
   subtype Attribute_Number is Natural range 0 .. 31;
   subtype Property_Number is Natural range 0 .. 31;

   use Z_Machine.Memory;

   function Parent
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number;

   function Sibling
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number;

   function Child
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number;

   procedure Remove
     (Story  : in out Story_Memory;
      Object : Object_Number);
   --  Take Object out of its parent's children.

   procedure Insert
     (Story       : in out Story_Memory;
      Object      : Object_Number;
      Destination : Object_Number);
   --  Make Object the first child of Destination.

   function Has_Attribute
     (Story     : Story_Memory;
      Object    : Object_Number;
      Attribute : Attribute_Number)
      return Boolean;

   procedure Set_Attribute
     (Story     : in out Story_Memory;
      Object    : Object_Number;
      Attribute : Attribute_Number;
      Value     : Boolean);

   function Name_Address
     (Story  : Story_Memory;
      Object : Object_Number)
      return Address;
   --  The address of Object's short name, or 0 if it has none.

   function Property_Address
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Address;
   --  The address of the data of Object's Property, or 0 if it hasn't
   --  got it.

   function Property_Length
     (Story        : Story_Memory;
      Data_Address : Address)
      return Natural;
   --  The length of the property whose data is at Data_Address, or 0 if
   --  Data_Address is 0.

   function Get_Property
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Word;
   --  The value of Object's Property, or the default if it hasn't got it.
   --  Raises Machine_Error if the property is longer than a word.

   procedure Put_Property
     (Story    : in out Story_Memory;
      Object   : Object_Number;
      Property : Property_Number;
      Value    : Word);
   --  Raises Machine_Error if Object hasn't got Property, or it is longer
   --  than a word.

   function Next_Property
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Property_Number;
   --  The property after Property in Object's table, or its first if
   --  Property is 0, or 0 if there is none. Raises Machine_Error if Object
   --  hasn't got Property.

end Z_Machine.Objects;
