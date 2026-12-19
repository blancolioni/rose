with Petal.Views;

package body Petal.Stream_Types is

   -------------
   -- Connect --
   -------------

   function Connect
     (Producer : String;
      Consumer : String)
      return Connection
   is

      function Is_Text (Name : String) return Boolean
      is (Name = ""
          or else Name = Rose.Command_Signatures.Code_Point_Name);
      --  Name is text: "" or Code_Point (#1724).

   begin
      if Producer = Consumer
        or else (Is_Text (Producer) and then Is_Text (Consumer))
      then
         return Direct;
      elsif Is_Text (Consumer) then
         return Text_Adapter;
      elsif Is_Text (Producer) then
         return Refused;
      else
         return View_Mapping;
      end if;
   end Connect;

   -----------------
   -- Output_Type --
   -----------------

   procedure Output_Type
     (Item  : Rose.Command_Signatures.Signature;
      Of_T  : out Boolean;
      Known : out Boolean;
      Id    : out Interfaces.Unsigned_64)
   is
      use Rose.Command_Signatures;

      procedure Read_Id (From : Positive; Limit : Natural);
      --  The type id that is the word of Item's text from From, which
      --  ends at a space, a line's end or Limit, if it is one.

      -------------
      -- Read_Id --
      -------------

      procedure Read_Id (From : Positive; Limit : Natural) is
         Last : Natural := From - 1;
      begin
         while Last < Limit
           and then Item.Text (Last + 1) not in ' ' | ASCII.LF
         loop
            Last := Last + 1;
         end loop;
         if Last >= From and then Petal.Views.Is_Id (Item.Text (From .. Last))
         then
            Known := True;
            Id := Petal.Views.Id_Value (Item.Text (From .. Last));
         end if;
      end Read_Id;

   begin
      Of_T := False;
      Known := False;
      Id := 0;

      --  "stream output 1 Core.Files.File_Info 16#...#".

      for Stream of Item.Streams (1 .. Item.Stream_Count) loop
         if Stream.Kind = Output_Stream and then Is_Typed (Stream) then
            Read_Id (Stream.Record_Name.Last + 2, Item.Length);
            return;
         end if;
      end loop;

      --  "carries Core.Files.File_Info 16#...#", or "carries T".

      for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
         if Is_Output_Stream (Item, Argument)
           and then Carries_Records (Argument)
         then
            if Is_Generic (Item)
              and then Carried (Item, Argument)
                         = Value (Item, Item.Type_Parameter)
            then
               Of_T := True;
            else
               for I in Argument.Carries.First .. Argument.Carries.Last loop
                  if Item.Text (I) = ' ' then
                     Read_Id (I + 1, Argument.Carries.Last);
                     exit;
                  end if;
               end loop;
            end if;
            return;
         end if;
      end loop;
   end Output_Type;

   --------------------
   -- Writes_Records --
   --------------------

   function Writes_Records
     (Item : Rose.Command_Signatures.Signature)
      return Boolean
   is
      use Rose.Command_Signatures;
   begin
      return (for some Stream of Item.Streams (1 .. Item.Stream_Count)
                => Stream.Kind = Output_Stream and then Is_Typed (Stream))
        or else (for some Argument of
                   Item.Arguments (1 .. Item.Argument_Count)
                 => Is_Output_Stream (Item, Argument)
                      and then Carries_Records (Argument));
   end Writes_Records;

end Petal.Stream_Types;
