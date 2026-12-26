--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

--  ENet network interface on top of SDPCM driver for CYW43439 on Raspberry
--  Pi Pico 2 W. The chip is connected by gSPI implemented with PIO, WLAN
--  frames are transferred by DMA (see Pico2wi.PIO_SPI).
--
--  The package owns the PIO SPI and its DMA channel, so instantiate it only
--  once.
--  Call Create, then start a Net.Generic_Receiver task for the interface.
--  The receiver task runs the driver state machine inside Receive.

with Ada.Real_Time;

with Net.Buffers;
with Net.Interfaces;
with Pico2wi.PIO_SPI;
with SDPCM.Generic_IO;
with System;

generic
   with package Resources is new SDPCM.Generic_Resources (<>);
   --  Firmware, NVRAM and CLM blob

   with package Network is new SDPCM.Generic_Network (<>);
   --  Generic SSID/Password access interface

   Send_Queue_Length : Positive := 4;
   --  Maximum number of packets waiting for sending. Send drops a packet
   --  when the queue is full, so the network stack never runs out of
   --  buffers for receiving.

package Enet_Pico2wi.Generic_Interface is

   type Ifnet (Priority : System.Priority := System.Default_Priority) is
     new Net.Interfaces.Ifnet_Type with private;

   procedure Create (Self : in out Ifnet'Class; Success : out Boolean);
   --  Power on the chip, detect it on gSPI bus and switch the bus to the
   --  little endian mode. Return Success = False on failure. The firmware
   --  is loaded later by the Receive procedure.

   overriding procedure Send
     (Self   : in out Ifnet;
      Packet : in out Net.Buffers.Buffer_Type);
   --  Queue the packet. It is sent by the receiver task.

   overriding procedure Receive
     (Self   : in out Ifnet;
      Packet : in out Net.Buffers.Buffer_Type);
   --  Drive the SDPCM state machine and send queued packets until a data
   --  packet is received.

   function Is_Starting (Self : Ifnet) return Boolean;
   --  The driver is still loading the firmware and configuring the chip

   function Is_Joined (Self : Ifnet) return Boolean;
   --  The interface is joined to the WiFi network

   function Is_Failed (Self : Ifnet) return Boolean;
   --  Join has failed, the driver will retry later

private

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

   package SDPCM_IO is new SDPCM.Generic_IO
     (Bus           => SPI_Bus,
      Timeouts      => Timeouts,
      Resources     => Resources,
      Network       => Network);

   protected type Buffer_Queue
     (Priority : System.Priority := System.Default_Priority)
   is
      procedure Put
        (Packet : in out Net.Buffers.Buffer_Type;
         Done   : out Boolean);
      --  Append Packet to the queue unless the queue is full

      procedure Get (Packet : in out Net.Buffers.Buffer_Type);
      --  Take the first packet, if any

      function Is_Empty return Boolean;
      --  There is no packet in the queue
   private
      pragma Priority (Priority);

      List  : Net.Buffers.Buffer_List;
      Count : Natural := 0;
   end Buffer_Queue;

   type Ifnet (Priority : System.Priority := System.Default_Priority) is
     new Net.Interfaces.Ifnet_Type with
   record
      Send_Queue : Buffer_Queue (Priority);
      State      : SDPCM_IO.State;
   end record;

   function Is_Starting (Self : Ifnet) return Boolean is
     (SDPCM_IO.Is_Starting (Self.State));

   function Is_Joined (Self : Ifnet) return Boolean is
     (SDPCM_IO.Is_Joined (Self.State));

   function Is_Failed (Self : Ifnet) return Boolean is
     (SDPCM_IO.Is_Failed (Self.State));

end Enet_Pico2wi.Generic_Interface;
