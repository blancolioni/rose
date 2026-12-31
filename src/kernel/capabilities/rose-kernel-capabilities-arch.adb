with System.Storage_Elements;

with Rose.Trace_Flags;
with Rose.Arch;
with Rose.Words;

with Rose.Kernel.Processes;

with Rose.Boot.Console;

package body Rose.Kernel.Capabilities.Arch is

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Invocation;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Endpoint_Id;
      use Rose.Words;
      --  The payload holds the first port in bits 0 .. 15, the access
      --  size in bits 16 .. 17, and the last port in bits 32 .. 47. The
      --  size was in the header's identifier until #1228.

      First_Port : constant Word_16 :=
                     Word_16 (Cap.Payload mod 65536);
      Last_Port  : constant Word_16 :=
                     Word_16 (Cap.Payload / 2 ** 32 mod 65536);
      Size       : constant Port_IO_Size :=
                     Port_IO_Size'Val
                       (Natural (Cap.Payload / 2 ** 16 mod 4));
      Log_Calls : constant Boolean :=
                    Rose.Kernel.Processes.Traces
                      (Rose.Kernel.Processes.Current_Process_Id,
                       Rose.Trace_Flags.Port_IO);

      procedure Send_To_Encoded_Port (Value : Word);
      procedure Send_To_First_Port (Value : Word);

      procedure Block_Transfer (Port_In : Boolean);
      --  A port-in or port-out cap invoked with a buffer moves the whole
      --  buffer from or to its first port, with rep insw or rep outsw:
      --  16-bit ports only, up to Port_Block_Bytes, and a writable buffer
      --  to read into (#205).

      procedure Derive_Port_Cap;

      procedure Log
        (Port  : Word_16;
         Value : Word;
         Force : Boolean := False);

      procedure Log_Error
        (Port    : Word_16;
         Value   : Word;
         Message : String);

      --------------------
      -- Block_Transfer --
      --------------------

      procedure Block_Transfer (Port_In : Boolean) is
         use type System.Storage_Elements.Storage_Count;
         Length : constant Natural :=
                    Natural
                      (System.Storage_Elements.Storage_Count'Min
                         (Params.Buffer_Length,
                          Rose.Init_Capabilities.Port_Block_Bytes + 1));
         --  A length past Port_Block_Bytes is refused below. It is capped
         --  first, so that it fits in a Natural at either width (#189).
      begin
         if Size /= Data_16
           or else Length = 0
           or else Length mod 2 /= 0
           or else Length > Rose.Init_Capabilities.Port_Block_Bytes
           or else (Port_In
                    and then not Params.Control.Flags (Writable_Buffer))
         then
            Log_Error (First_Port, Word (Length), "bad block transfer");
            Rose.Kernel.Processes.Return_Error (Params, Request_Error);
            return;
         end if;

         if Port_In then
            Rose.Arch.Port_In_16_Block
              (First_Port, Params.Buffer_Address, Length / 2);
         else
            Rose.Arch.Port_Out_16_Block
              (First_Port, Params.Buffer_Address, Length / 2);
         end if;

         Params.Control.Flags (Send_Buffer) := False;
         Params.Control.Flags (Writable_Buffer) := False;
         Params.Control.Flags (Send_Words) := False;
      end Block_Transfer;

      ---------------------
      -- Derive_Port_Cap --
      ---------------------

      procedure Derive_Port_Cap is
         package Init_Caps renames Rose.Init_Capabilities;
         use type Rose.Capabilities.Capability;
         Pid      : constant Rose.Kernel.Processes.Process_Id :=
                      Rose.Kernel.Processes.Current_Process_Id;
         Endpoint : constant Word := Params.Data (0);
         Size     : constant Word := Params.Data (1);
         First    : constant Word := Params.Data (2);
         Last     : constant Word := Params.Data (3);
         New_Cap  : Rose.Capabilities.Capability;
      begin
         if not Params.Control.Flags (Send_Words)
           or else Params.Control.Last_Sent_Word /= 3
           or else Endpoint not in
             Init_Caps.Port_Out_Endpoint .. Init_Caps.Port_In_Range_Endpoint
           or else Size > Init_Caps.Port_Size_32
           or else First > Last
           or else First < Word (First_Port)
           or else Last > Word (Last_Port)
         then
            Rose.Kernel.Processes.Return_Error (Params, Request_Error);
            return;
         end if;

         New_Cap := Rose.Kernel.Processes.Create_Cap (Pid);

         if New_Cap = Rose.Capabilities.Null_Capability then
            Rose.Kernel.Processes.Return_Error (Params, Out_Of_Capabilities);
            return;
         end if;

         Rose.Kernel.Processes.Set_Cap
           (Pid    => Pid,
            Cap    => New_Cap,
            Layout =>
              (Header  =>
                 (Cap_Type   => Rose.Capabilities.Layout.Arch_Cap,
                  Endpoint   => Rose.Objects.Endpoint_Index (Endpoint),
                  others     => <>),
               Payload =>
                 Rose.Objects.Object_Id (First)
               + Rose.Objects.Object_Id (Size) * 2 ** 16
               + Rose.Objects.Object_Id (Last) * 2 ** 32));

         Params.Control.Flags :=
           (Reply => True, Send_Caps => True, others => False);
         Params.Control.Last_Sent_Cap := 0;
         Params.Caps (0) := New_Cap;
      end Derive_Port_Cap;

      ---------
      -- Log --
      ---------

      procedure Log
        (Port  : Word_16;
         Value : Word;
         Force : Boolean := False)
      is
         use Rose.Boot.Console;
         Port_Out : constant Boolean :=
                      Rose.Objects.Endpoint_Id (Cap.Header.Endpoint)
                      in Port_Out_Range_Endpoint | Port_Out_Endpoint;
      begin
         if Log_Calls or else Force then
            Put ("port-");
            Put (if Port_Out then "out" else "in");
            Put (": ");
            Put (Port);
            Put (if Port_Out then " " else " -> ");
            case Size is
            when Data_8 =>
               Put (Word_8 (Value));
            when Data_16 =>
               Put (Word_16 (Value));
            when Data_32 =>
               Put (Word_32 (Value));
            when Data_64 =>
               Put ("64-bit port not available");
            end case;
            New_Line;
         end if;
      end Log;

      ---------------
      -- Log_Error --
      ---------------

      procedure Log_Error
        (Port    : Word_16;
         Value   : Word;
         Message : String)
      is
      begin
         Rose.Boot.Console.Put ("arch-cap: error: ");
         Rose.Boot.Console.Put (Message);
         Rose.Boot.Console.Put (" while executing: ");
         Log (Port, Value, True);
      end Log_Error;

      --------------------------
      -- Send_To_Encoded_Port --
      --------------------------

      procedure Send_To_Encoded_Port (Value : Word) is
         Offset : constant Word_16 := Word_16 (Value mod 256);
         Data   : constant Word    := Value / 256;
      begin
         if Offset < 255
           and then First_Port + Offset <= Last_Port
         then
            case Size is
               when Data_8 =>
                  Log (First_Port + Offset, Data);
                  Rose.Arch.Port_Out_8
                    (Port  => First_Port + Offset,
                     Value => Word_8 (Data));
               when Data_16 =>
                  Log (First_Port + Offset, Data);
                  Rose.Arch.Port_Out_16
                    (Port  => First_Port + Offset,
                     Value => Word_16 (Data));
               when others =>
                  Log_Error (First_Port + Offset, Data,
                             "bad size for encoded port");
            end case;
         end if;
      end Send_To_Encoded_Port;

      ------------------------
      -- Send_To_First_Port --
      ------------------------

      procedure Send_To_First_Port (Value : Word) is
      begin
         Log (First_Port, Value);
         case Size is
            when Data_8 =>
               Rose.Arch.Port_Out_8
                 (Port  => First_Port,
                  Value => Word_8 (Value mod 256));
            when Data_16 =>
               Rose.Arch.Port_Out_16
                 (Port  => First_Port,
                  Value => Word_16 (Value mod 65536));
            when Data_32 =>
               Rose.Arch.Port_Out_32
                 (Port  => First_Port,
                  Value => Word_32 (Value));
            when Data_64 =>
               null;
         end case;
      end Send_To_First_Port;

   begin
      if Params.Control.Flags (Send_Buffer)
        and then Rose.Objects.Endpoint_Id (Cap.Header.Endpoint)
                   in Port_In_Endpoint | Port_Out_Endpoint
      then
         Block_Transfer
           (Port_In =>
              Rose.Objects.Endpoint_Id (Cap.Header.Endpoint)
            = Port_In_Endpoint);
         Rose.Kernel.Processes.Set_Current_State
           (Rose.Kernel.Processes.Current_Process_Id,
            Rose.Kernel.Processes.Ready);
         return;
      end if;

      case Rose.Objects.Endpoint_Id (Cap.Header.Endpoint) is
         when Port_Out_Range_Endpoint =>
            if Size in Data_8 | Data_16 then
               Rose.Invocation.For_Each_Sent_Word
                 (Params.all, Send_To_Encoded_Port'Access);
            elsif Size = Data_32 then
               declare
                  Index : Parameter_Word_Index := 0;
                  --  A group is a word of port offsets and four values:
                  --  eight words hold one group (#985).
                  Last  : constant Parameter_Word_Index :=
                            (if Params.Control.Last_Sent_Word >= 4
                             then 1
                             else 0);
               begin
                  while Index < Last loop
                     declare
                        Ports  : Word := Params.Data (Index);
                        Data   : constant array (1 .. 4) of Word_32 :=
                                   (Word_32 (Params.Data (Index + 1)),
                                    Word_32 (Params.Data (Index + 2)),
                                    Word_32 (Params.Data (Index + 3)),
                                    Word_32 (Params.Data (Index + 4)));
                        Offset : Word_16;
                     begin

                        for I in Data'Range loop
                           Offset := Word_16 (Ports mod 256);
                           Ports := Ports / 256;

                           if Offset < 255
                             and then First_Port + Offset < Last_Port
                           then
                              Log (First_Port + Offset,
                                   Word (Data (I)));
                              Rose.Arch.Port_Out_32
                                (Port  => First_Port + Offset,
                                 Value => Data (I));
                           end if;
                        end loop;
                     end;
                     Index := Index + 5;
                  end loop;
               end;
            end if;

            Params.Control.Flags (Send_Words) := False;

         when Port_Out_Endpoint =>
            Rose.Invocation.For_Each_Sent_Word
              (Params.all, Send_To_First_Port'Access);
            Params.Control.Flags (Send_Words) := False;

         when Port_In_Range_Endpoint | Port_In_Endpoint =>
            if Params.Control.Flags (Recv_Words) then
               for I in 0 .. Params.Control.Last_Recv_Word loop
                  case Size is
                     when Data_8 =>
                        declare
                           Port : Word_16 := First_Port;
                        begin
                           if Params.Control.Flags (Send_Words)
                             and then I <= Params.Control.Last_Sent_Word
                           then
                              Port := Port + Word_16 (Params.Data (I));
                           end if;

                           if Port in First_Port .. Last_Port then
                              Params.Data (I) :=
                                Word (Rose.Arch.Port_In_8 (Port));
                              Log (Port, Params.Data (I));
                           else
                              Log_Error (Port, 0, "bad port");
                              Params.Data (I) := Word'Last;
                           end if;
                        end;

                     when Data_16 | Data_32 =>

                        --  With an offset, the whole value must be in the
                        --  range, as a PCI device's registers are (#295).
                        --  Without one, the first port is read, as before.

                        declare
                           Port  : Word_16 := First_Port;
                           Width : constant Word_16 :=
                                     (if Size = Data_16 then 2 else 4);
                           Valid : Boolean := True;
                        begin
                           if Params.Control.Flags (Send_Words)
                             and then I <= Params.Control.Last_Sent_Word
                           then
                              Valid := Params.Data (I) < 256;
                              Port := Port + Word_16 (Params.Data (I) mod 256);
                              Valid := Valid
                                and then Port in First_Port .. Last_Port
                                and then Last_Port - Port >= Width - 1;
                           end if;

                           if not Valid then
                              Log_Error (Port, 0, "bad port");
                              Params.Data (I) := Word'Last;
                           elsif Size = Data_16 then
                              Params.Data (I) :=
                                Word (Rose.Arch.Port_In_16 (Port));
                              Log (Port, Params.Data (I));
                           else
                              Params.Data (I) :=
                                Word (Rose.Arch.Port_In_32 (Port));
                              Log (Port, Params.Data (I));
                           end if;
                        end;
                     when Data_64 =>
                        Log_Error (First_Port, 0, "64-bit not available");
                  end case;
               end loop;
            end if;

            Params.Control.Last_Sent_Word := Params.Control.Last_Recv_Word;
            Params.Control.Flags (Send_Words) :=
              Params.Control.Flags (Recv_Words);

         when Derive_Endpoint =>
            Derive_Port_Cap;

         when others =>
            Rose.Boot.Console.Put ("arch-cap: bad endpoint: ");
            Rose.Boot.Console.Put (Rose.Words.Word_8 (Cap.Header.Endpoint));
            Rose.Boot.Console.New_Line;

      end case;

      Rose.Kernel.Processes.Set_Current_State
        (Rose.Kernel.Processes.Current_Process_Id,
         Rose.Kernel.Processes.Ready);

   end Handle;

end Rose.Kernel.Capabilities.Arch;
