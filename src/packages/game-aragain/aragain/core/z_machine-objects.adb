package body Z_Machine.Objects is

   Parent_Offset   : constant Address := 4;
   Sibling_Offset  : constant Address := 5;
   Child_Offset    : constant Address := 6;
   Property_Offset : constant Address := 7;
   --  Each object is 4 bytes of attributes, then these.

   Attribute_Bits : constant array (0 .. 7) of Byte :=
                      (128, 64, 32, 16, 8, 4, 2, 1);
   --  The bit of attribute N in its byte is Attribute_Bits (N mod 8):
   --  attribute 0 is the top bit of the first byte. This is a table, not
   --  2 ** (7 - N mod 8), because the userland run-time system has no
   --  exponentiation of modular types.

   function Object_Address
     (Story  : Story_Memory;
      Object : Object_Number)
      return Address
     with Pre => Object /= 0;
   --  The address of Object's entry: after the 31 property defaults.

   function First_Property (Story : Story_Memory;
                            Object : Object_Number)
                            return Address
     with Pre => Object /= 0;
   --  The address of the size byte of Object's first property.

   function Relation
     (Story  : Story_Memory;
      Object : Object_Number;
      Offset : Address)
      return Object_Number;
   --  Object's parent, sibling or child, as Offset says.

   procedure Set_Relation
     (Story  : in out Story_Memory;
      Object : Object_Number;
      Offset : Address;
      Value  : Object_Number);

   procedure Check_Object (Object : Object_Number);
   --  Raises Machine_Error if Object is 0.

   ------------------
   -- Check_Object --
   ------------------

   procedure Check_Object (Object : Object_Number) is
   begin
      if Object = 0 then
         raise Machine_Error with "a property of object 0";
      end if;
   end Check_Object;

   -----------
   -- Child --
   -----------

   function Child
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number
   is (Relation (Story, Object, Child_Offset));

   --------------------
   -- First_Property --
   --------------------

   function First_Property (Story : Story_Memory;
                            Object : Object_Number)
                            return Address
   is
      Table : constant Address :=
                Address
                  (Get_Word (Story,
                   Object_Address (Story, Object) + Property_Offset));
   begin
      return Table + 1 + 2 * Address (Get_Byte (Story, Table));
   end First_Property;

   ------------------
   -- Get_Property --
   ------------------

   function Get_Property
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Word
   is
      Data : Address;
   begin
      Check_Object (Object);
      Data := Property_Address (Story, Object, Property);
      if Data = 0 then
         return Get_Word
           (Story,
            Address (Get_Word (Story, Header_Objects))
            + 2 * Address (Property - 1));
      end if;

      case Property_Length (Story, Data) is
         when 1 =>
            return Word (Get_Byte (Story, Data));
         when 2 =>
            return Get_Word (Story, Data);
         when others =>
            raise Machine_Error with
              "get_prop of property" & Property_Number'Image (Property)
              & " of object" & Object_Number'Image (Object)
              & ", which is longer than a word";
      end case;
   end Get_Property;

   -------------------
   -- Has_Attribute --
   -------------------

   function Has_Attribute
     (Story     : Story_Memory;
      Object    : Object_Number;
      Attribute : Attribute_Number)
      return Boolean
   is
   begin
      if Object = 0 then
         return False;
      end if;
      return (Get_Byte (Story,
              Object_Address (Story, Object) + Address (Attribute / 8))
              and Attribute_Bits (Attribute mod 8)) /= 0;
   end Has_Attribute;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Story       : in out Story_Memory;
      Object      : Object_Number;
      Destination : Object_Number)
   is
   begin
      if Object = 0 or else Destination = 0 then
         return;
      end if;
      Remove (Story, Object);
      Set_Relation (Story, Object, Sibling_Offset,
                    Child (Story, Destination));
      Set_Relation (Story, Destination, Child_Offset, Object);
      Set_Relation (Story, Object, Parent_Offset, Destination);
   end Insert;

   ------------------
   -- Name_Address --
   ------------------

   function Name_Address
     (Story  : Story_Memory;
      Object : Object_Number)
      return Address
   is
      Table : Address;
   begin
      if Object = 0 then
         return 0;
      end if;
      Table :=
        Address
          (Get_Word (Story,
           Object_Address (Story, Object) + Property_Offset));
      if Get_Byte (Story, Table) = 0 then
         return 0;
      end if;
      return Table + 1;
   end Name_Address;

   -------------------
   -- Next_Property --
   -------------------

   function Next_Property
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Property_Number
   is
      Data : Address;
   begin
      Check_Object (Object);
      if Property = 0 then
         return Property_Number
           (Get_Byte (Story, First_Property (Story, Object)) mod 32);
      end if;

      Data := Property_Address (Story, Object, Property);
      if Data = 0 then
         raise Machine_Error with
           "get_next_prop of property" & Property_Number'Image (Property)
           & ", which object" & Object_Number'Image (Object)
           & " hasn't got";
      end if;

      return Property_Number
        (Get_Byte (Story,
         Data + Address (Property_Length (Story, Data))) mod 32);
   end Next_Property;

   --------------------
   -- Object_Address --
   --------------------

   function Object_Address
     (Story  : Story_Memory;
      Object : Object_Number)
      return Address
   is (Address (Get_Word (Story, Header_Objects)) + 31 * 2
       + 9 * Address (Object - 1));

   ------------
   -- Parent --
   ------------

   function Parent
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number
   is (Relation (Story, Object, Parent_Offset));

   ----------------------
   -- Property_Address --
   ----------------------

   function Property_Address
     (Story    : Story_Memory;
      Object   : Object_Number;
      Property : Property_Number)
      return Address
   is
      Current : Address;
      Size    : Byte;
   begin
      if Object = 0 then
         return 0;
      end if;

      Current := First_Property (Story, Object);
      loop
         Size := Get_Byte (Story, Current);
         exit when Size = 0;
         if Natural (Size mod 32) = Property then
            return Current + 1;
         elsif Natural (Size mod 32) < Property then
            exit;
         end if;
         Current := Current + 2 + Address (Size / 32);
      end loop;
      return 0;
   end Property_Address;

   ---------------------
   -- Property_Length --
   ---------------------

   function Property_Length
     (Story        : Story_Memory;
      Data_Address : Address)
      return Natural
   is
   begin
      if Data_Address = 0 then
         return 0;
      end if;
      return Natural (Get_Byte (Story, Data_Address - 1) / 32) + 1;
   end Property_Length;

   ------------------
   -- Put_Property --
   ------------------

   procedure Put_Property
     (Story    : in out Story_Memory;
      Object   : Object_Number;
      Property : Property_Number;
      Value    : Word)
   is
      Data : Address;
   begin
      Check_Object (Object);
      Data := Property_Address (Story, Object, Property);
      if Data = 0 then
         raise Machine_Error with
           "put_prop of property" & Property_Number'Image (Property)
           & ", which object" & Object_Number'Image (Object)
           & " hasn't got";
      end if;

      case Property_Length (Story, Data) is
         when 1 =>
            Set_Byte (Story, Data, Byte (Value mod 256));
         when 2 =>
            Set_Word (Story, Data, Value);
         when others =>
            raise Machine_Error with
              "put_prop of property" & Property_Number'Image (Property)
              & " of object" & Object_Number'Image (Object)
              & ", which is longer than a word";
      end case;
   end Put_Property;

   --------------
   -- Relation --
   --------------

   function Relation
     (Story  : Story_Memory;
      Object : Object_Number;
      Offset : Address)
      return Object_Number
   is
   begin
      if Object = 0 then
         return 0;
      end if;
      return Object_Number
        (Get_Byte (Story, Object_Address (Story, Object) + Offset));
   end Relation;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (Story  : in out Story_Memory;
      Object : Object_Number)
   is
      Old_Parent : constant Object_Number := Parent (Story, Object);
      Current    : Object_Number;
   begin
      if Object = 0 or else Old_Parent = 0 then
         return;
      end if;

      if Child (Story, Old_Parent) = Object then
         Set_Relation (Story, Old_Parent, Child_Offset,
                       Sibling (Story, Object));
      else
         Current := Child (Story, Old_Parent);
         while Current /= 0
           and then Sibling (Story, Current) /= Object
         loop
            Current := Sibling (Story, Current);
         end loop;
         if Current /= 0 then
            Set_Relation (Story, Current, Sibling_Offset,
                          Sibling (Story, Object));
         end if;
      end if;

      Set_Relation (Story, Object, Parent_Offset, 0);
      Set_Relation (Story, Object, Sibling_Offset, 0);
   end Remove;

   -------------------
   -- Set_Attribute --
   -------------------

   procedure Set_Attribute
     (Story     : in out Story_Memory;
      Object    : Object_Number;
      Attribute : Attribute_Number;
      Value     : Boolean)
   is
      Place : Address;
      Bit   : constant Byte := Attribute_Bits (Attribute mod 8);
   begin
      if Object = 0 then
         return;
      end if;
      Place := Object_Address (Story, Object) + Address (Attribute / 8);
      if Value then
         Set_Byte (Story, Place, Get_Byte (Story, Place) or Bit);
      else
         Set_Byte (Story, Place, Get_Byte (Story, Place) and not Bit);
      end if;
   end Set_Attribute;

   ------------------
   -- Set_Relation --
   ------------------

   procedure Set_Relation
     (Story  : in out Story_Memory;
      Object : Object_Number;
      Offset : Address;
      Value  : Object_Number)
   is
   begin
      Set_Byte (Story, Object_Address (Story, Object) + Offset,
                Byte (Value));
   end Set_Relation;

   -------------
   -- Sibling --
   -------------

   function Sibling
     (Story  : Story_Memory;
      Object : Object_Number)
      return Object_Number
   is (Relation (Story, Object, Sibling_Offset));

end Z_Machine.Objects;
