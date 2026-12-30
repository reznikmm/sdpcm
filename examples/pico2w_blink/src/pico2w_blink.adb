--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

pragma Ada_2022;

with Ada.Real_Time;
with Ada.Text_IO;
with Interfaces;
with System;
with HAL;

with Pico2wi.PIO_SPI;

with SDPCM.Generic_Mapped_Resources;
with SDPCM.Generic_IO;

with WiFi_Credentials;

procedure Pico2W_Blink is

   --  Bus interface implementaion
   -------------------------------

   package SPI_Bus is new SDPCM.Generic_Bus
     (Read_Backplane_Register  => Pico2wi.PIO_SPI.gSPI.Read_Backplane_Register,
      Write_Backplane_Register =>
        Pico2wi.PIO_SPI.gSPI.Write_Backplane_Register,
      Write_Prefix_Length      => Pico2wi.PIO_SPI.gSPI.Word'Length,
      Write_Prefix             => Pico2wi.PIO_SPI.gSPI.Write_Prefix,
      Start_Writing_WLAN       => Pico2wi.PIO_SPI.gSPI.Write_WLAN,
      Start_Reading_WLAN       => Pico2wi.PIO_SPI.gSPI.Read_WLAN,
      Start_Writing_Backplane  => Pico2wi.PIO_SPI.gSPI.Start_Writing_Backplane,
      Is_Ready                 => Pico2wi.PIO_SPI.gSPI.Is_Ready,
      Available_Packet_Length  => Pico2wi.PIO_SPI.gSPI.Available_Packet_Length,
      Clear_Error              => Pico2wi.PIO_SPI.gSPI.Clear_Error);

   --  Timeout interface implementation
   ------------------------------------
   use type Ada.Real_Time.Time;

   function New_Timeout (Second : Natural) return Ada.Real_Time.Time is
     (Ada.Real_Time.Clock + Ada.Real_Time.Seconds (Second));

   function Is_Expired (Value : Ada.Real_Time.Time) return Boolean is
     (Value < Ada.Real_Time.Clock);

   package Timeouts is new SDPCM.Generic_Timeouts
     (Timeout     => Ada.Real_Time.Time,
      New_Timeout => New_Timeout,
      Is_Expired  => Is_Expired);

   --  Resource interface implementation
   -------------------------------------

   package Firmware is new SDPCM.Generic_Mapped_Resources
     (Address         => System'To_Address (16#103c0000#),
      Firmware_Length => 224192,
      NVRAM_Length    => 16#300#,
      CLM_Blob_Length => 984);

   --  Network interface implementation
   ------------------------------------

   package Network is new SDPCM.Generic_Network
     (WiFi_Credentials.SSID,
      WiFi_Credentials.Password,
      Security => SDPCM.WPA2_AES);

   package SDPCM_IO is new SDPCM.Generic_IO
     (Bus       => SPI_Bus,
      Timeouts  => Timeouts,
      Resources => Firmware.Resources,
      Network   => Network);

   procedure Delay_Milliseconds (Value : Natural);

   ------------------------
   -- Delay_Milliseconds --
   ------------------------

   procedure Delay_Milliseconds (Value : Natural) is
   begin
      delay until Ada.Real_Time.Clock + Ada.Real_Time.Milliseconds (Value);
   end Delay_Milliseconds;

   LED_Period : constant Ada.Real_Time.Time_Span := Ada.Real_Time.Seconds (1);

   Ok : Boolean;

   Buffer : SDPCM.Buffer_Byte_Array (1 .. 1600);
   State  : SDPCM_IO.State;
   Prev   : Ada.Real_Time.Time;
   LED    : Boolean := False;
begin
   Ada.Text_IO.Put_Line ("SSID                => " & WiFi_Credentials.SSID);
   Ada.Text_IO.Put_Line ("Password            => " & WiFi_Credentials.Password);
   declare
      First : HAL.UInt8 with
         Import, Address => System'To_Address (16#103c0000#);
   begin
      Ada.Text_IO.Put_Line ("First firmware byte => " & First'Image);
   end;

   Pico2wi.PIO_SPI.Configure_GPIO (Power_On => True);

   for J in 1 .. 4 loop
      Delay_Milliseconds (2);
      Pico2wi.PIO_SPI.gSPI.Detect_Chip (Ok);
      exit when Ok;
   end loop;

   pragma Assert (Ok);

   Pico2wi.PIO_SPI.gSPI.Switch_Endian (Ok);
   pragma Assert (Ok);

   Prev := Ada.Real_Time.Clock;

   loop
      declare
         use all type SDPCM_IO.Action_Kind;
         Action : SDPCM_IO.Action;
      begin
         SDPCM_IO.Poll
           (State,
            Buffer,
            Action => Action);

         if Action.Kind = Process_Packet then
            Ada.Text_IO.Put_Line
              ("Got " & Integer'Image (Action.Span.To - Action.Span.From + 1));
         elsif Ada.Real_Time.Clock > Prev + LED_Period then
            Prev := Ada.Real_Time.Clock;

            LED := not LED;

            Ada.Text_IO.Put_Line ("LED      => " & LED'Image);
            SDPCM_IO.Set_GPIO (Interfaces.Unsigned_32 (Boolean'Pos (LED)));
            --  Turn LED ON or OFF
         end if;

         case Action.Kind is
            when SDPCM_IO.Idle =>
               Delay_Milliseconds (1);
            when SDPCM_IO.Continue =>
               null;
            when SDPCM_IO.Sleep =>
               Delay_Milliseconds (Action.Milliseconds);
            when SDPCM_IO.Complete_IO =>
               if Pico2wi.PIO_SPI.gSPI.Is_Transfer_Pending then
                  --  Just wait for the end of DMA transfer
                  while Pico2wi.PIO_SPI.Is_DMA_Busy loop
                     null;
                  end loop;

                  Pico2wi.PIO_SPI.gSPI.Complete_Transfer;
               end if;
            when SDPCM_IO.Process_Packet =>
               null;
         end case;
      end;
   end loop;
end Pico2W_Blink;
