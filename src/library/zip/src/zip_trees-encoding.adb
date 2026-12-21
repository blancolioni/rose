package body Zip_Trees.Encoding is

   type Code_Point is range 0 .. 16#10_FFFF#;

   type Upper_Half is
     array (Character range Character'Val (128) .. Character'Val (255))
     of Code_Point;

   Code_Page_437 : constant Upper_Half :=
     [16#00C7#, 16#00FC#, 16#00E9#, 16#00E2#, 16#00E4#, 16#00E0#, 16#00E5#,
      16#00E7#, 16#00EA#, 16#00EB#, 16#00E8#, 16#00EF#, 16#00EE#, 16#00EC#,
      16#00C4#, 16#00C5#, 16#00C9#, 16#00E6#, 16#00C6#, 16#00F4#, 16#00F6#,
      16#00F2#, 16#00FB#, 16#00F9#, 16#00FF#, 16#00D6#, 16#00DC#, 16#00A2#,
      16#00A3#, 16#00A5#, 16#20A7#, 16#0192#, 16#00E1#, 16#00ED#, 16#00F3#,
      16#00FA#, 16#00F1#, 16#00D1#, 16#00AA#, 16#00BA#, 16#00BF#, 16#2310#,
      16#00AC#, 16#00BD#, 16#00BC#, 16#00A1#, 16#00AB#, 16#00BB#, 16#2591#,
      16#2592#, 16#2593#, 16#2502#, 16#2524#, 16#2561#, 16#2562#, 16#2556#,
      16#2555#, 16#2563#, 16#2551#, 16#2557#, 16#255D#, 16#255C#, 16#255B#,
      16#2510#, 16#2514#, 16#2534#, 16#252C#, 16#251C#, 16#2500#, 16#253C#,
      16#255E#, 16#255F#, 16#255A#, 16#2554#, 16#2569#, 16#2566#, 16#2560#,
      16#2550#, 16#256C#, 16#2567#, 16#2568#, 16#2564#, 16#2565#, 16#2559#,
      16#2558#, 16#2552#, 16#2553#, 16#256B#, 16#256A#, 16#2518#, 16#250C#,
      16#2588#, 16#2584#, 16#258C#, 16#2590#, 16#2580#, 16#03B1#, 16#00DF#,
      16#0393#, 16#03C0#, 16#03A3#, 16#03C3#, 16#00B5#, 16#03C4#, 16#03A6#,
      16#0398#, 16#03A9#, 16#03B4#, 16#221E#, 16#03C6#, 16#03B5#, 16#2229#,
      16#2261#, 16#00B1#, 16#2265#, 16#2264#, 16#2320#, 16#2321#, 16#00F7#,
      16#2248#, 16#00B0#, 16#2219#, 16#00B7#, 16#221A#, 16#207F#, 16#00B2#,
      16#25A0#, 16#00A0#];

   function UTF_8 (Point : Code_Point) return String;
   --  Point's encoding, of one to three bytes, as the table needs

   ------------------------
   -- From_Code_Page_437 --
   ------------------------

   function From_Code_Page_437 (Text : String) return String is
      Result : String (1 .. 3 * Text'Length);
      Last   : Natural := 0;
   begin
      for Char of Text loop
         declare
            Encoded : constant String :=
              (if Char < Character'Val (128) then [1 => Char]
               else UTF_8 (Code_Page_437 (Char)));
         begin
            Result (Last + 1 .. Last + Encoded'Length) := Encoded;
            Last := Last + Encoded'Length;
         end;
      end loop;
      return Result (1 .. Last);
   end From_Code_Page_437;

   -----------
   -- UTF_8 --
   -----------

   function UTF_8 (Point : Code_Point) return String is
      function Byte (Value : Code_Point) return Character is
        (Character'Val (Natural (Value)));
   begin
      if Point < 16#80# then
         return [1 => Byte (Point)];
      elsif Point < 16#800# then
         return [Byte (16#C0# + Point / 64), Byte (16#80# + Point mod 64)];
      else
         return [Byte (16#E0# + Point / 4096),
                 Byte (16#80# + Point / 64 mod 64),
                 Byte (16#80# + Point mod 64)];
      end if;
   end UTF_8;

   -----------------
   -- Valid_UTF_8 --
   -----------------

   function Valid_UTF_8 (Text : String) return Boolean is
      Index : Natural := Text'First;
   begin
      while Index <= Text'Last loop
         declare
            Lead  : constant Natural := Character'Pos (Text (Index));
            Count : Natural;
            Point : Natural;
            Least : Natural;
         begin
            if Lead < 16#80# then
               Count := 0;
               Point := Lead;
               Least := 0;
            elsif Lead in 16#C0# .. 16#DF# then
               Count := 1;
               Point := Lead - 16#C0#;
               Least := 16#80#;
            elsif Lead in 16#E0# .. 16#EF# then
               Count := 2;
               Point := Lead - 16#E0#;
               Least := 16#800#;
            elsif Lead in 16#F0# .. 16#F4# then
               Count := 3;
               Point := Lead - 16#F0#;
               Least := 16#1_0000#;
            else
               return False;
            end if;

            if Index + Count > Text'Last then
               return False;
            end if;

            for Next in Index + 1 .. Index + Count loop
               declare
                  Byte : constant Natural := Character'Pos (Text (Next));
               begin
                  if Byte not in 16#80# .. 16#BF# then
                     return False;
                  end if;
                  Point := Point * 64 + Byte - 16#80#;
               end;
            end loop;

            if Point < Least
              or else Point in 16#D800# .. 16#DFFF#
              or else Point > 16#10_FFFF#
            then
               return False;
            end if;

            Index := Index + Count + 1;
         end;
      end loop;
      return True;
   end Valid_UTF_8;

end Zip_Trees.Encoding;
