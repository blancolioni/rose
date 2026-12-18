package body Trellis_Sign_In is

   -----------
   -- Place --
   -----------

   function Place
     (Width, Height : Rose.Words.Word;
      Root_Width    : Natural;
      Root_Height   : Natural)
      return Trellis_Layout.Rectangle
   is
      use type Rose.Words.Word;

      function Cut (Size : Rose.Words.Word; Limit : Natural) return Natural
      is (if Size >= Rose.Words.Word (Limit) then Limit
          else Natural (Size));
      --  Size, or Limit if it is larger. No word overflows.

      W : constant Natural := Cut (Width, Root_Width);
      H : constant Natural := Cut (Height, Root_Height);
   begin
      if W = 0 or else H = 0 then
         return (others => <>);
      end if;

      return (X      => (Root_Width - W) / 2,
              Y      => (Root_Height - H) / 2,
              Width  => W,
              Height => H);
   end Place;

end Trellis_Sign_In;
