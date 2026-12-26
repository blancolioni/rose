with System.Storage_Elements;

package Files is

   --  Reading the files that the tests of Rose.X509 take (#1861).

   function Read (Path : String) return System.Storage_Elements.Storage_Array;
   --  The bytes of the file Path, indexed from 1.

   function Text
     (Item : String)
      return System.Storage_Elements.Storage_Array;
   --  Item's characters, as bytes indexed from 1.

end Files;
