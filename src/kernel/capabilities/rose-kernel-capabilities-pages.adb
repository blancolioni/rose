with Rose.Kernel.Physical_Memory;
with Rose.Kernel.Processes;

package body Rose.Kernel.Capabilities.Pages is

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      Pid : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
   begin
      case Cap.Header.Endpoint is
         when Identity_Map_Page =>
            declare
               Physical_Page : constant Physical_Page_Address :=
                                 Page_Object_Id_To_Physical_Page_Address
                                   (Cap.Payload);
               Virtual_Page  : constant Virtual_Page_Address :=
                                 Virtual_Page_Address (Physical_Page);
            begin
               Rose.Kernel.Processes.Map_Page
                 (Pid       => Pid,
                  Virtual_Page  => Virtual_Page,
                  Physical_Page => Physical_Page,
                  Readable      => True,
                  Writable      => True,
                  Executable    => False,
                  User          => True);
            end;

            Params.Control.Flags :=
              (Rose.Invocation.Reply => True, others => False);

            Rose.Kernel.Processes.Set_Current_State
              (Pid, Rose.Kernel.Processes.Ready);

         when Map_Device_Range | Map_Uncached_Device_Range =>
            declare
               use Rose.Invocation;
               use Rose.Words;
               use type Rose.Objects.Endpoint_Index;
               Uncached   : constant Boolean :=
                              Cap.Header.Endpoint
                                = Map_Uncached_Device_Range;
               Range_Id   : constant Rose.Objects.Object_Id :=
                              Cap.Payload
                              - Rose.Objects.Page_Object_Id'First;
               First_Page : constant Physical_Page_Address :=
                              Physical_Page_Address
                                (Range_Id mod 2 ** 32);
               Range_Pages : constant Word :=
                               Word (Range_Id / 2 ** 32);
               Address     : constant Word := Params.Data (0);
               Page_Count  : constant Word :=
                               (if Params.Control.Flags (Send_Words)
                                  and then Params.Control.Last_Sent_Word = 1
                                then Params.Data (1)
                                else Range_Pages);
               Valid       : Boolean :=
                              Params.Control.Flags (Send_Words)
                              and then Params.Control.Last_Sent_Word <= 1
                              and then Page_Count <= Range_Pages
                              and then Address mod Physical_Page_Bytes = 0
                              and then Address >= Device_Window_Base
                              and then Address < Device_Window_Bound
                              and then Page_Count > 0
                              and then Page_Count
                                <= (Device_Window_Bound - Address)
                                   / Physical_Page_Bytes;
            begin
               if Valid then
                  for I in 0 .. Page_Count - 1 loop
                     if Rose.Kernel.Physical_Memory.Is_RAM
                       (First_Page + Physical_Page_Address (I))
                     then
                        Valid := False;
                        exit;
                     end if;
                  end loop;
               end if;

               if Valid then
                  for I in 0 .. Page_Count - 1 loop
                     Rose.Kernel.Processes.Map_Page
                       (Pid           => Pid,
                        Virtual_Page  =>
                          Virtual_Address_To_Page
                            (Virtual_Address
                               (Address + I * Physical_Page_Bytes)),
                        Physical_Page =>
                          First_Page + Physical_Page_Address (I),
                        Readable      => True,
                        Writable      => True,
                        Executable    => False,
                        User          => True,
                        Cache_Disable => Uncached);
                  end loop;

                  Params.Control.Flags :=
                    (Reply => True, Send_Words => True, others => False);
                  Params.Control.Last_Sent_Word := 0;
                  Params.Data (0) := Range_Pages;
               else
                  Rose.Kernel.Processes.Return_Error (Params, Request_Error);
               end if;
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Pid, Rose.Kernel.Processes.Ready);

         when Map_Image_Range =>
            declare
               use Rose.Invocation;
               use Rose.Words;
               Range_Id    : constant Rose.Objects.Object_Id :=
                               Cap.Payload
                               - Rose.Objects.Page_Object_Id'First;
               First_Page  : constant Physical_Page_Address :=
                               Physical_Page_Address
                                 (Range_Id mod 2 ** 32);
               Range_Pages : constant Word :=
                               Word (Range_Id / 2 ** 32);
               Has_Words   : constant Boolean :=
                               Params.Control.Flags (Send_Words);
               Address     : constant Word := Params.Data (0);
               Offset      : constant Word := Params.Data (1);
               Page_Count  : constant Word := Params.Data (2);
               Valid       : constant Boolean :=
                               not Has_Words
                               or else
                                 (Params.Control.Last_Sent_Word = 2
                                  and then Address mod Physical_Page_Bytes
                                    = 0
                                  and then Address >= Device_Window_Base
                                  and then Address < Device_Window_Bound
                                  and then Page_Count > 0
                                  and then Page_Count
                                    <= (Device_Window_Bound - Address)
                                       / Physical_Page_Bytes
                                  and then Offset <= Range_Pages
                                  and then Page_Count
                                    <= Range_Pages - Offset);
            begin
               if not Valid then
                  Rose.Kernel.Processes.Return_Error (Params, Request_Error);
               else
                  if Has_Words then
                     for I in 0 .. Page_Count - 1 loop
                        declare
                           Page : constant Virtual_Page_Address :=
                                    Virtual_Address_To_Page
                                      (Virtual_Address
                                         (Address
                                          + I * Physical_Page_Bytes));
                        begin
                           --  Unmapping invalidates the old page's
                           --  translation, which mapping alone doesn't.
                           Rose.Kernel.Processes.Unmap_Page (Pid, Page);
                           Rose.Kernel.Processes.Map_Page
                             (Pid           => Pid,
                              Virtual_Page  => Page,
                              Physical_Page =>
                                First_Page
                              + Physical_Page_Address (Offset + I),
                              Readable      => True,
                              Writable      => False,
                              Executable    => False,
                              User          => True);
                        end;
                     end loop;
                  end if;

                  Params.Control.Flags :=
                    (Reply => True, Send_Words => True, others => False);
                  Params.Control.Last_Sent_Word := 0;
                  Params.Data (0) := Range_Pages;
               end if;
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Pid, Rose.Kernel.Processes.Ready);

         when Identity_Map_Range =>
            declare
               use Rose.Invocation;
               use Rose.Words;
               Range_Id   : constant Rose.Objects.Object_Id :=
                              Cap.Payload
                              - Rose.Objects.Page_Object_Id'First;
               First_Page : constant Physical_Page_Address :=
                              Physical_Page_Address
                                (Range_Id mod 2 ** 32);
               Page_Count : constant Word :=
                              Word (Range_Id / 2 ** 32);
               Valid      : Boolean :=
                              Page_Count > 0
                              and then First_Page < Identity_Range_Bound
                              and then Page_Count
                                <= Identity_Range_Bound
                                   - Word (First_Page);
            begin
               if Valid then
                  for I in 0 .. Page_Count - 1 loop
                     if Rose.Kernel.Physical_Memory.Is_RAM
                       (First_Page + Physical_Page_Address (I))
                     then
                        Valid := False;
                        exit;
                     end if;
                  end loop;
               end if;

               if Valid then
                  for I in 0 .. Page_Count - 1 loop
                     declare
                        Page : constant Physical_Page_Address :=
                                 First_Page + Physical_Page_Address (I);
                     begin
                        Rose.Kernel.Processes.Map_Page
                          (Pid           => Pid,
                           Virtual_Page  => Virtual_Page_Address (Page),
                           Physical_Page => Page,
                           Readable      => True,
                           Writable      => True,
                           Executable    => False,
                           User          => True);
                     end;
                  end loop;

                  Params.Control.Flags := (Reply => True, others => False);
               else
                  Rose.Kernel.Processes.Return_Error (Params, Request_Error);
               end if;
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Pid, Rose.Kernel.Processes.Ready);

         when others =>
            null;
      end case;

   end Handle;

end Rose.Kernel.Capabilities.Pages;
