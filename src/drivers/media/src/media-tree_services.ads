with Read_Only_Trees.Services;

package Media.Tree_Services is

   --  The service of a volume's tree (ADR 0078, section 4). media reuses
   --  each service for the volumes that come later, so an object of an
   --  older epoch is always of a stick that has gone, and says so.

   type Media_Service is
     new Read_Only_Trees.Services.Tree_Service with null record;

   Gone_Reason : constant String := "the stick has gone";
   --  Why an operation on a tree of a stick that has gone fails, through
   --  a cap of any of its objects (ADR 0078, section 7).

   overriding function Changed_Reason (Service : Media_Service) return String
   is (Gone_Reason);

end Media.Tree_Services;
