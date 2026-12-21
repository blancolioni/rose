package body Http.Responses is

   CRLF : constant String := Character'Val (13) & Character'Val (10);

   function Image (Value : Natural) return String;
   --  Value in decimal, without a leading space.

   function Lower (Text : String) return String;
   --  Text with its ASCII capitals in lower case.

   ------------------
   -- Content_Type --
   ------------------

   function Content_Type (Name : String) return String is
      Dot : Natural := 0;
   begin
      for I in reverse Name'Range loop
         exit when Name (I) = '/';
         if Name (I) = '.' then
            Dot := I;
            exit;
         end if;
      end loop;

      if Dot = 0 then
         return "application/octet-stream";
      end if;

      declare
         Extension : constant String := Lower (Name (Dot + 1 .. Name'Last));
      begin
         if Extension = "html" or else Extension = "htm" then
            return "text/html; charset=utf-8";
         elsif Extension = "css" then
            return "text/css; charset=utf-8";
         elsif Extension = "txt" or else Extension = "adb"
           or else Extension = "ads" or else Extension = "idl"
           or else Extension = "md" or else Extension = "hs"
           or else Extension = "scm"
         then
            return "text/plain; charset=utf-8";
         elsif Extension = "js" then
            return "text/javascript; charset=utf-8";
         elsif Extension = "json" then
            return "application/json";
         elsif Extension = "svg" then
            return "image/svg+xml";
         elsif Extension = "png" then
            return "image/png";
         elsif Extension = "jpg" or else Extension = "jpeg" then
            return "image/jpeg";
         elsif Extension = "gif" then
            return "image/gif";
         elsif Extension = "ico" then
            return "image/x-icon";
         elsif Extension = "qoi" then
            return "image/qoi";
         elsif Extension = "pdf" then
            return "application/pdf";
         else
            return "application/octet-stream";
         end if;
      end;
   end Content_Type;

   --------------------
   -- Encode_Segment --
   --------------------

   function Encode_Segment (Name : String) return String is
      Hex_Digits : constant String := "0123456789ABCDEF";
   begin
      for I in Name'Range loop
         if Name (I) not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                          | '-' | '.' | '_' | '~'
         then
            declare
               Code : constant Natural := Character'Pos (Name (I));
            begin
               return Name (Name'First .. I - 1)
                 & '%' & Hex_Digits (Code / 16 + 1)
                 & Hex_Digits (Code mod 16 + 1)
                 & Encode_Segment (Name (I + 1 .. Name'Last));
            end;
         end if;
      end loop;
      return Name;
   end Encode_Segment;

   ----------------
   -- Error_Page --
   ----------------

   function Error_Page (Status : Natural; Detail : String) return String is
      Title : constant String := Image (Status) & " " & Reason (Status);
   begin
      return "<!DOCTYPE html>" & CRLF
        & "<html><head><meta charset=""utf-8""><title>" & Title
        & "</title></head>" & CRLF
        & "<body><h1>" & Title & "</h1>" & CRLF
        & (if Detail = "" then ""
           else "<p>" & Escape (Detail) & "</p>" & CRLF)
        & "</body></html>" & CRLF;
   end Error_Page;

   ------------
   -- Escape --
   ------------

   function Escape (Text : String) return String is
   begin
      for I in Text'Range loop
         declare
            Reference : constant String :=
              (case Text (I) is
                  when '&'    => "&amp;",
                  when '<'    => "&lt;",
                  when '>'    => "&gt;",
                  when '"'    => "&quot;",
                  when '''    => "&#39;",
                  when others => "");
         begin
            if Reference /= "" then
               return Text (Text'First .. I - 1) & Reference
                 & Escape (Text (I + 1 .. Text'Last));
            end if;
         end;
      end loop;
      return Text;
   end Escape;

   -----------
   -- Field --
   -----------

   function Field (Name, Value : String) return String
   is (Name & ": " & Value & CRLF);

   ----------
   -- Head --
   ----------

   function Head
     (Status       : Natural;
      Content_Type : String;
      Length       : Ada.Streams.Stream_Element_Count;
      Fields       : String := "")
      return String
   is
      Length_Image : constant String :=
        Ada.Streams.Stream_Element_Count'Image (Length);
   begin
      return "HTTP/1.1 " & Image (Status) & " " & Reason (Status) & CRLF
        & Field ("Content-Type", Content_Type)
        & Field ("Content-Length",
                 Length_Image (Length_Image'First + 1 .. Length_Image'Last))
        & Field ("Connection", "close")
        & Field ("Server", Server)
        & Fields
        & CRLF;
   end Head;

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   -----------
   -- Lower --
   -----------

   function Lower (Text : String) return String is
      Result : String := Text;
   begin
      for Ch of Result loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;
      return Result;
   end Lower;

   ------------
   -- Reason --
   ------------

   function Reason (Status : Natural) return String is
   begin
      case Status is
         when 200 => return "OK";
         when 301 => return "Moved Permanently";
         when 400 => return "Bad Request";
         when 404 => return "Not Found";
         when 405 => return "Method Not Allowed";
         when 413 => return "Content Too Large";
         when 431 => return "Request Header Fields Too Large";
         when 500 => return "Internal Server Error";
         when 505 => return "HTTP Version Not Supported";
         when others => return "";
      end case;
   end Reason;

end Http.Responses;
