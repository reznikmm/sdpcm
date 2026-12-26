--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with System;

with Enet_Pico2wi.Generic_Interface;
with Net.Buffers;
with Net.DHCP;
with Net.Interfaces;
with SDPCM.Generic_Mapped_Resources;

with WiFi_Credentials;

package Global is

   procedure Initialize;

   --  Firmware resources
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

   package Pico2wi_Interfaces is new Enet_Pico2wi.Generic_Interface
     (Firmware.Resources,
      Network);

   MAC : aliased Pico2wi_Interfaces.Ifnet;

   DHCP : Net.DHCP.Client;

   procedure ICMP_Handler
     (Ifnet  : in out Net.Interfaces.Ifnet_Type'Class;
      Packet : in out Net.Buffers.Buffer_Type);
   --  Custom ICMP handler to print ICMP echo responses

end Global;
