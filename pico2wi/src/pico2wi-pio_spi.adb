--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: MIT
----------------------------------------------------------------

with Ada.Real_Time;

with HAL;

with RP.GPIO;
with Pico2wi.Generic_PIO_SPI;

package body Pico2wi.PIO_SPI is

   --  Pins connected to CYW43439 on Raspberry Pi Pico 2 W, the same as on
   --  Pico W

   GP23 : RP.GPIO.GPIO_Point := (Pin => 23);
   GP24 : RP.GPIO.GPIO_Point := (Pin => 24);
   GP25 : RP.GPIO.GPIO_Point := (Pin => 25);
   GP29 : RP.GPIO.GPIO_Point := (Pin => 29);

   procedure Delay_Milliseconds (Value : Positive);

   package SPI is new Pico2wi.Generic_PIO_SPI
     (WL_ON  => GP23,
      WL_D   => GP24,
      WL_CS  => GP25,
      WL_CLK => GP29,
      P      => 0,
      SM     => 0,
      DMA_Channel => DMA_Channel,
      TX_Trigger  => RP.DMA.PIO0_TX0,
      RX_Trigger  => RP.DMA.PIO0_RX0);

   procedure Chip_Select (On : Boolean) renames SPI.Chip_Select;
   procedure Power_On renames SPI.Power_On;
   procedure Finish_Transfer renames SPI.Finish_SPI;
   function Is_DMA_Busy return Boolean renames SPI.Is_DMA_Busy;
   procedure Configure_PIO renames SPI.Configure_PIO;

   --------------------
   -- Configure_GPIO --
   --------------------

   procedure Configure_GPIO (Power_On : Boolean) is
   begin
      SPI.Configure_GPIO;

      if Power_On then
         Delay_Milliseconds (100);
         SPI.Power_On;
         Delay_Milliseconds (50);
         SPI.Configure_PIO;
      end if;
   end Configure_GPIO;

   ------------------------
   -- Delay_Milliseconds --
   ------------------------

   procedure Delay_Milliseconds (Value : Positive) is
      use type Ada.Real_Time.Time;
   begin
      delay until Ada.Real_Time.Clock + Ada.Real_Time.Milliseconds (Value);
   end Delay_Milliseconds;

   ----------
   -- Read --
   ----------

   procedure Read (Data : out SDPCM.Buffer_Byte_Array) is
      Raw : HAL.UInt8_Array (Data'Range)
        with Import, Address => Data'Address;
   begin
      SPI.Read_SPI (Raw);
   end Read;

   -----------
   -- Write --
   -----------

   procedure Write (Data : SDPCM.Buffer_Byte_Array) is
      Raw : HAL.UInt8_Array (Data'Range)
        with Import, Address => Data'Address;
   begin
      SPI.Write_SPI (Raw);
   end Write;

   ----------------
   -- Start_Read --
   ----------------

   procedure Start_Read (Data : out SDPCM.Buffer_Byte_Array) is
      Raw : HAL.UInt8_Array (Data'Range)
        with Import, Address => Data'Address;
   begin
      SPI.Start_Read_SPI (Raw);
   end Start_Read;

   -----------------
   -- Start_Write --
   -----------------

   procedure Start_Write (Data : SDPCM.Buffer_Byte_Array) is
      Raw : HAL.UInt8_Array (Data'Range)
        with Import, Address => Data'Address;
   begin
      SPI.Start_Write_SPI (Raw);
   end Start_Write;

end Pico2wi.PIO_SPI;
