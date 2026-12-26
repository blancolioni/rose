with System.Storage_Elements;

package Rose.Crypto.X25519
  with SPARK_Mode
is

   --  X25519 (RFC 7748, section 5): the key exchange that Rose offers in
   --  its ClientHello (ADR 0071). A private key is 32 random bytes from
   --  the caller; its public key is X25519 of it and the base point 9;
   --  and two sides that swap public keys get the same shared secret,
   --  X25519 of their own private key and the other's public key.
   --
   --  It takes the same time whatever the keys are: a Montgomery ladder
   --  of 255 steps that swaps by mask, and field arithmetic in sixteen
   --  16-bit limbs whose carries and final reduction use no branches.
   --  The bounds that keep the limbs from overflowing are proved, not
   --  checked, since checking them as the program runs would branch on
   --  secret values.

   pragma Pure;

   Key_Length : constant := 32;

   subtype Scalar is
     System.Storage_Elements.Storage_Array (1 .. Key_Length);
   --  A private key, little-endian. X25519 clamps it as RFC 7748 says:
   --  the low three bits and the top bit cleared, and bit 254 set.

   subtype Point is
     System.Storage_Elements.Storage_Array (1 .. Key_Length);
   --  The u-coordinate of a point, little-endian. The top bit of a point
   --  given to X25519 is ignored, and a value of p or more is taken as
   --  it is, mod p, as RFC 7748 says.

   Base_Point : constant Point := (9, others => 0);

   function X25519
     (K : Scalar;
      U : Point)
      return Point;
   --  RFC 7748's X25519 function: K times the point with u-coordinate U.

   function Public_Key (Private_Key : Scalar) return Point
   is (X25519 (Private_Key, Base_Point));

   procedure Shared_Secret
     (Private_Key : Scalar;
      Peer        : Point;
      Secret      : out Point;
      Valid       : out Boolean);
   --  Secret is X25519 of Private_Key and the peer's public key. Valid is
   --  False if Secret is all zeros, which a peer that sent a point of
   --  small order gets: TLS 1.3 refuses that (RFC 8446, section 7.4.2).

end Rose.Crypto.X25519;
