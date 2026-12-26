package body Rose.TLS.Alerts is

   use System.Storage_Elements;

   Warning : constant Storage_Element := 1;
   Fatal   : constant Storage_Element := 2;

   procedure Fail
     (Item        : in out Closure;
      Description : Alert_Description);
   --  Note the first error alert.

   -----------------
   -- Can_Receive --
   -----------------

   function Can_Receive (Item : Closure) return Boolean is
   begin
      return not Item.Received_Close and then not Item.Failed;
   end Can_Receive;

   --------------
   -- Can_Send --
   --------------

   function Can_Send (Item : Closure) return Boolean is
   begin
      return not Item.Sent_Close and then not Item.Failed;
   end Can_Send;

   ------------
   -- Decode --
   ------------

   procedure Decode
     (Fragment    : System.Storage_Elements.Storage_Array;
      Description : out Alert_Description;
      Result      : out Outcome)
   is
   begin
      if Fragment'Length /= Alert_Length then
         Description := Close_Notify;
         Result := Failure (Decode_Error);
      else
         Description := Alert_Description (Fragment (Fragment'Last));
         Result := Success;
      end if;
   end Decode;

   ------------
   -- Encode --
   ------------

   function Encode (Description : Alert_Description) return Alert_Bytes is
   begin
      return ((if Is_Closure (Description) then Warning else Fatal),
              Storage_Element (Description));
   end Encode;

   -----------------
   -- Error_Alert --
   -----------------

   function Error_Alert (Item : Closure) return Alert_Description is
   begin
      return Item.Error;
   end Error_Alert;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Item        : in out Closure;
      Description : Alert_Description)
   is
   begin
      if not Item.Failed then
         Item.Failed := True;
         Item.Error := Description;
      end if;
   end Fail;

   ----------------
   -- Has_Failed --
   ----------------

   function Has_Failed (Item : Closure) return Boolean is
   begin
      return Item.Failed;
   end Has_Failed;

   --------------
   -- Received --
   --------------

   procedure Received
     (Item        : in out Closure;
      Description : Alert_Description)
   is
   begin
      if Description = Close_Notify then
         Item.Received_Close := True;
      elsif not Is_Closure (Description) then
         Fail (Item, Description);
      end if;
   end Received;

   ----------
   -- Sent --
   ----------

   procedure Sent
     (Item        : in out Closure;
      Description : Alert_Description)
   is
   begin
      if Description = Close_Notify then
         Item.Sent_Close := True;
      elsif not Is_Closure (Description) then
         Fail (Item, Description);
      end if;
   end Sent;

   -----------
   -- Start --
   -----------

   procedure Start (Item : out Closure) is
   begin
      Item := (others => <>);
   end Start;

end Rose.TLS.Alerts;
