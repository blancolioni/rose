with System.Storage_Elements;

package Rose.TLS.Alerts is

   --  Alerts (RFC 8446, section 6), and the end of a connection: each
   --  side says close_notify before it stops sending, unless it sent an
   --  error alert, so that a connection that is cut short can be told
   --  from one that ended (#1863).

   pragma Pure;

   Alert_Length : constant := 2;

   subtype Alert_Bytes is
     System.Storage_Elements.Storage_Array (1 .. Alert_Length);

   function Is_Closure (Description : Alert_Description) return Boolean
   is (Description = Close_Notify or else Description = User_Canceled);
   --  The two closure alerts. Every other alert is an error, and ends
   --  the connection (section 6.2), whatever its level says.

   function Encode (Description : Alert_Description) return Alert_Bytes;
   --  An alert: level warning for a closure alert, fatal for the others.

   procedure Decode
     (Fragment    : System.Storage_Elements.Storage_Array;
      Description : out Alert_Description;
      Result      : out Outcome);
   --  The alert in the fragment of an alert record, which is
   --  decode_error unless it is two bytes. The level is ignored.

   type Closure is private;
   --  What each side has said about the end of the connection.

   procedure Start (Item : out Closure);
   --  A connection that is open both ways.

   procedure Sent
     (Item        : in out Closure;
      Description : Alert_Description);
   --  This side sent an alert.

   procedure Received
     (Item        : in out Closure;
      Description : Alert_Description);
   --  The peer sent an alert.

   function Can_Send (Item : Closure) return Boolean;
   --  False once this side sent close_notify or an error alert, or the
   --  peer sent an error alert.

   function Can_Receive (Item : Closure) return Boolean;
   --  False once the peer sent close_notify or an error alert, or this
   --  side sent an error alert. A connection that ends while this is
   --  True was cut short, and what was read may be incomplete.

   function Has_Failed (Item : Closure) return Boolean;
   --  True if either side sent an error alert.

   function Error_Alert (Item : Closure) return Alert_Description
     with Pre => Has_Failed (Item);
   --  The first error alert sent by either side.

private

   type Closure is
      record
         Sent_Close     : Boolean := False;
         Received_Close : Boolean := False;
         Failed         : Boolean := False;
         Error          : Alert_Description := Close_Notify;
      end record;

end Rose.TLS.Alerts;
