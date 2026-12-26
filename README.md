SDPCM
=====

[![Build status](https://github.com/reznikmm/sdpcm/actions/workflows/alire.yml/badge.svg)](https://github.com/reznikmm/sdpcm/actions/workflows/alire.yml)
[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/sdpcm.json)](https://alire.ada.dev/crates/sdpcm.html)
[![REUSE status](https://api.reuse.software/badge/github.com/reznikmm/sdpcm)](https://api.reuse.software/info/github.com/reznikmm/sdpcm)

> Ada WiFi driver for Broadcom/Cypress/Infineon FullMAC chips

SDPCM (Serial Data / Packet Communication Mechanism) is the protocol used
between a host and Broadcom/Cypress/Infineon WiFi chips connected over SDIO
or SPI. This repository provides an Ada implementation of the host side of
SDPCM/BCDC and drivers for three boards, so embedded Ada applications could
join a WiFi network and exchange Ethernet frames, for instance, with the
[ENet IP stack](https://github.com/stcarrez/ada-enet).

## Supported hardware

| Board | MCU | WiFi chip | Bus | Crates |
|---|---|---|---|---|
| Raspberry Pi Pico W | RP2040 | CYW43439 | gSPI (PIO + DMA) | `picowi`, `enet_picowi` |
| Raspberry Pi Pico 2 W | RP2350 | CYW43439 | gSPI (PIO + DMA) | `pico2wi`, `enet_pico2wi` |
| EMW3165 module | STM32F411 | BCM43362 | SDIO 4-bit (DMA) | `enet_bcm43362` |

## Features

* Firmware, NVRAM and CLM blob upload (from flash or any other storage)
* Joining a WPA/WPA2-PSK (or open) network
* Rejoin after a failed join; reconnection after deauth or beacon loss is
  done by the firmware and followed by the driver through firmware events
* SDPCM bus credits and wireless flow control
* Non-blocking driver core: a state machine advanced by `Poll`, it never
  waits and never allocates memory
* Asynchronous (DMA) frame transfers and firmware upload on all boards
* No copying of packet data with ENet: link layer headers go to the space
  reserved before the Ethernet header (`enet.Headroom`)
* Works with Ravenscar (light-tasking) and no-tasking runtimes

## Crates

### `sdpcm`

The core: the SDPCM/BCDC protocol driver (`SDPCM.Generic_IO`) and the bus
layers it works on:

* `SDPCM.Generic_SPI` - gSPI bus (CYW43439)
* `SDPCM.Generic_SDIO` - SDIO bus (BCM43362), built on CMD52/CMD53
  provided by the host. Short transfers are synchronous, frames and the
  firmware upload are asynchronous (for instance, DMA).

The core doesn't depend on any MCU.

### `picowi`

Raspberry Pi Pico W support: gSPI over a PIO state machine with DMA
transfers (`Picowi.PIO_SPI`, DMA channel 11). Depends on `sdpcm`,
`rp2040_hal` and `pico_bsp`.

### `enet_picowi`

ENet network interface for Raspberry Pi Pico W (`Enet_Picowi.Generic_Interface`).
The receiver task waits for DMA completion on `DMA_IRQ_0`.

### `pico2wi`, `enet_pico2wi`

The same as `picowi` and `enet_picowi`, but for Raspberry Pi Pico 2 W. These
are separate crates, because RP2350 needs `rp2040_hal` 3.x, which has another
API and requires a runtime with `Ada.Real_Time` (`light_tasking_rp2350`).

### `enet_bcm43362`

ENet network interface for BCM43362 connected to the STM32F4 SDIO host
(`Enet_BCM43362.Generic_Interface`), for instance, the EMW3165 module.
SDIO pins and the reset pin are generic formals with EMW3165 defaults.
CMD52 and short CMD53 use the polling SDIO host, frames and the firmware
upload use DMA2 Stream 3. Depends on
[aa_stm32_drivers](https://github.com/reznikmm/aa_stm32_drivers).

## Install

Add crates as dependencies to your project with Alire:

    alr with enet_picowi    # Raspberry Pi Pico W with ENet
    alr with enet_pico2wi   # Raspberry Pi Pico 2 W with ENet
    alr with enet_bcm43362  # EMW3165 with ENet
    alr with picowi         # Pico W without IP stack
    alr with sdpcm          # Just the driver core

The ENet interfaces need a packet buffer headroom that is not released yet.
Until then pin `enet` to the branch:

```toml
[[pins]]
enet = { url='https://github.com/stcarrez/ada-enet' }
```

Pico 2 W crates also need `rp2040_hal` 3.x, which is not in the Alire index
yet:

```toml
[[pins]]
rp2040_hal = { url='https://github.com/JeremyGrosser/rp2040_hal', branch='3.x' }
```

The crates set `enet.Headroom` (22 for Pico W and Pico 2 W, 18 for BCM43362) and
`enet.Default_Random = "none"` themselves.

## Usage

The driver core is a generic package with four interfaces:

```ada
generic
   with package Bus is new SDPCM.Generic_Bus (<>);
   with package Timeouts is new SDPCM.Generic_Timeouts (<>);
   with package Resources is new SDPCM.Generic_Resources (<>);
   with package Network is new SDPCM.Generic_Network (<>);
   Chip : Chip_Profile := CYW43439;
package SDPCM.Generic_IO is
```

The ENet interfaces instantiate it for you, then you provide only
`Resources` and `Network`.

### Firmware access

The driver reads firmware blobs through a generic package:

```ada
generic
   with procedure Read
     (Kind   : Resource_Kind;
      Offset : Natural;
      Data   : out Byte_Array;
      Last   : out Natural);
   --  Read a part of the resource of given Kind starting from Offset

   with function Length (Kind : Resource_Kind) return Natural;
   --  Length of the resource of given Kind in bytes
package Generic_Resources is
end Generic_Resources;
```

There are resources of the following kinds:
* **Firmware** - the main firmware binary for the WiFi chip
* **NVRAM** - NVRAM configuration data
* **CLM_Blob** - Country Localization Module blob for regulatory compliance
  (CYW43439 only)

The blobs could be stored in flash memory, on an SD card, or embedded as
constants in your application. The NVRAM length (rounded up to a word)
defines the size of the NVRAM area in the chip RAM.

For the common case where the blobs are stored one after another in
memory, use `SDPCM.Generic_Mapped_Resources`:

```ada
generic
   Address         : System.Address;
   Firmware_Length : Positive;
   NVRAM_Length    : Positive;
   CLM_Blob_Length : Natural;
package SDPCM.Generic_Mapped_Resources is
   procedure Read (...);
   function Length (Kind : Resource_Kind) return Natural;

   package Resources is new SDPCM.Generic_Resources (Read, Length);
end SDPCM.Generic_Mapped_Resources;
```

### Network configuration

```ada
generic
   with function SSID return String;
   with function Password return String;
   with function Security return SDPCM.Security_Mode;
   --  None, WPA_TKIP or WPA2_AES
package Generic_Network is
end Generic_Network;
```

### Raspberry Pi Pico W

```ada
function SSID return String is ("guest");
function Password return String is ("guest123");

package Network is new SDPCM.Generic_Network
  (SSID, Password, Security => SDPCM.WPA2_AES);

package Firmware is new SDPCM.Generic_Mapped_Resources
  (Address         => System'To_Address (16#101c0000#),
   Firmware_Length => 224192,
   NVRAM_Length    => 16#300#,
   CLM_Blob_Length => 984);

package WiFi is new Enet_Picowi.Generic_Interface
  (Resources => Firmware.Resources,
   Network   => Network);

MAC : aliased WiFi.Ifnet;
```

`Picowi.PIO_SPI` uses PIO0 state machine 0 and DMA channel 11, `Enet_Picowi` handles
`DMA_IRQ_0`.

### Raspberry Pi Pico 2 W

Use `Enet_Pico2wi.Generic_Interface` the same way. The PIO, DMA channel and
interrupt are the same too. Set the chip and the board in `alire.toml`:

```toml
[configuration.values]
rp2040_hal.Device = "RP2350A"
light_tasking_rp2350.Board = "rpi_pico2"
light_tasking_rp2350.Max_CPUs = 1
```

### EMW3165

```ada
package Firmware is new SDPCM.Generic_Mapped_Resources
  (Address         => System'To_Address (16#0804_0000#),
   Firmware_Length => 210432,
   NVRAM_Length    => 1024,
   CLM_Blob_Length => 0);

package WiFi is new Enet_BCM43362.Generic_Interface
  (Resources => Firmware.Resources,
   Network   => Network);  --  The same as for Pico W

MAC : aliased WiFi.Ifnet;
```

`Enet_BCM43362.Generic_Interface` has optional formals: SDIO and reset
pins, `DMA_Priority` and `Bus_Speed` (24 MHz by default; the real SDIO_CK
is SDIOCLK divided by an integer, so it depends on the PLL Q divider).

### Running the interface

Call `Create`, then start a `Net.Generic_Receiver` task for the interface.
All ENet interfaces have the same API:

```ada
procedure Create (Self : in out Ifnet'Class; Success : out Boolean);
--  Detect the chip. The firmware is loaded later by Receive

function Is_Starting (Self : Ifnet) return Boolean;
--  The driver is still loading the firmware and configuring the chip

function Is_Joined (Self : Ifnet) return Boolean;
--  The interface is joined to the WiFi network

function Is_Failed (Self : Ifnet) return Boolean;
--  Join has failed, the driver will retry later
```

The receiver task loads the firmware, joins the network and then receives
and sends packets inside `Receive`. See `examples/*/src/global.adb`.

`Send` puts a packet into a queue of `Send_Queue_Length` packets (4 by
default) and drops it when the queue is full, like a NIC with a full TX
ring. This way the queue never takes all buffers needed to receive frames.

## Examples

The examples take the WiFi network name and password from `WIFI_SSID` and
`WIFI_PASSWORD` environment variables (`guest`/`guest123` by default):

    WIFI_SSID=MyNet WIFI_PASSWORD=secret alr -C examples/enet_ping build -- -s

The `-s` switch forces recompilation when the credentials change.

### `blink` - Pico W without IP stack

Located in `./examples/blink`. It runs on a no-tasking runtime, starts the
chip, joins the network and blinks the LED connected to the WiFi chip.
It can't send IP packets.

**Requirements:** Raspberry Pi Pico W,
[pico-debug](https://github.com/majbthrd/pico-debug/) and OpenOCD,
[CYW43439 firmware](#raspberry-pi-pico-w-firmware).

    alr -C examples/blink build
    cd examples/blink/bin
    openocd -f board/pico-debug.cfg -c 'program blink.bin verify reset exit 0x10000000'

### `enet_ping` - Pico W with ENet

Located in `./examples/enet_ping`. It uses the `light_tasking_rp2040`
runtime, gets an address by DHCP and pings the gateway.

Text output goes through ARM semihosting, so it works only with a
debugger attached. Semihosting stops the CPU for each output, so keep
the output rare, otherwise it delays the network traffic.

**Requirements:** Raspberry Pi Pico W,
[pico-debug](https://github.com/majbthrd/pico-debug/) and OpenOCD,
[CYW43439 firmware](#raspberry-pi-pico-w-firmware).

```shell
alr -C examples/enet_ping build
cd examples/enet_ping
openocd -f board/pico-debug.cfg -c 'program bin/enet_ping.bin verify reset exit 0x10000000'
openocd -f board/pico-debug.cfg
```

In a second terminal run gdb: `alr -C examples/enet_ping exec arm-eabi-gdb`

```
target extended-remote :3333
monitor arm semihosting enable
mon reset init
cont
```

You can also use GNAT Studio to build, flash and run the demo in the
debugger. See ping in the "Messages" view.

### `pico2w_blink`, `pico2w_ping` - Pico 2 W

Located in `./examples/pico2w_blink` and `./examples/pico2w_ping`. They do the
same as `blink` and `enet_ping`, but use the `light_tasking_rp2350` runtime.
**They have been built, but not tested on hardware yet.**

The firmware is expected at `0x103c0000`, the last 256 KB of the 4 MB flash.
Hold BOOTSEL while connecting the board, then flash with
[picotool](https://github.com/raspberrypi/picotool):

```shell
alr -C examples/pico2w_ping build
picotool load firmware.bin -o 0x103c0000
picotool load examples/pico2w_ping/bin/pico2w_ping.bin -o 0x10000000
```

Text output goes through ARM semihosting. A program that prints without a
debugger attached stops with a HardFault, so run it with a debug probe and an
OpenOCD version that supports RP2350:

```shell
openocd -f interface/cmsis-dap.cfg -f target/rp2350.cfg -c 'adapter speed 5000'
```

Then connect gdb as described for `enet_ping`.

### `emw3165_ping` - EMW3165 with ENet

Located in `./examples/emw3165_ping`. It uses the `light_tasking_stm32f4xx`
runtime (STM32F411 with 26 MHz HSE), gets an address by DHCP and pings the
gateway. Text output goes to USART2 (TX PA2, RX PA3).

**Requirements:** EMW3165 module, ST-Link,
[BCM43362 firmware](#bcm43362-firmware-on-emw3165) flashed at `0x08040000`.

```shell
alr -C examples/emw3165_ping build
st-flash --connect-under-reset write examples/emw3165_ping/bin/emw3165_ping.bin 0x08000000
```

## Firmware

**Note:** Firmware blobs for Broadcom WiFi chipsets are not included in this
repository for intellectual property reasons, i.e. to avoid unnecessarily
mixing free with non-free code.

### Raspberry Pi Pico W firmware

* Version: 7.95.49 (2271bb6 CY) CRC: b7a28ef3 Date: Mon 2021-11-29 22:50:27 PST Ucode Ver: 1043.2162 FWID 01-c51d9400
  * Source: https://github.com/georgerobotics/cyw43-driver
  * CLM RaspberryPi.PicoW 1.29.4 ClmImport: 1.47.1 v5 22/06/24
  * *Note*: NVRAM was changed in Nov 2024 (commit `cf924bb`) to set
    > `pa2ga0=-168,7161,-820`
  * This version is used in `pico-sdk`, but stored in C `.h` files.
    To fetch and convert them to binaries run:
	```shell
	./scripts/fetch_firmware.sh
	```

* Version: 7.95.61 (abcd531 CY) CRC: 4528a809 Date: Wed 2023-01-11 10:29:38 PST Ucode Ver: 1043.2169 FWID 01-7afb0879
  * Source: https://github.com/yogaxpto/pico-conduit/ cyw43-firmware/
  * The same CLM RaspberryPi.PicoW 1.29.4 ClmImport: 1.47.1 v5 22/06/24
  * NVRAM still uses `pa2ga0=-168,6649,-778`
  * **I haven't tried it yet**.

* Version: 7.95.62 (b03806e CY) CRC: ffda5346 Date: Sun 2023-04-02 23:45:28 PDT Ucode Ver: 1043.2169 FWID 01-d07ed25
  * Source: https://github.com/tabemann/cyw43-firmware
  * https://github.com/tabemann/zeptoforth/blob/master/extra/rp_common/cyw43/cyw43_nvram.fs
  * CLM 9.10.39 1.29.4 ClmImport: 1.36.3 Broadcom-0.0 2023-04-02 
  * **I haven't tried it yet**.

* Version: 7.95.88 (cf1d613 CY) CRC: e12ff094 Date: Wed 2024-06-05 06:36:00 PDT Ucode Ver: 1043.2171 FWID 01-7b7cf51a
  * Source: https://github.com/Infineon/wifi-host-driver/blob/release-v4.3.1/WHD/COMPONENT_WIFI5/resources/firmware/COMPONENT_43439/43439A0.bin
  * CLM 9.10.39 1.29.4 ClmImport: 1.36.3 Broadcom-0.0 2024-04-16
    * Source: https://github.com/Infineon/wifi-resources/raw/refs/tags/release-v2.0.4/clm/COMPONENT_WIFI5/COMPONENT_43439/COMPONENT_MURATA-1YN/43439A0.clm_blob
  * NVRAM: N/A
  * **I haven't tried it yet**.

### BCM43362 firmware on EMW3165

1. Pad BCM43362 firmware to 64 block (I have 210432 bytes)
2. Pad NVRAM to 64 block (I have 1024 bytes)
3. Flash BCM43362 firmware and NVRAM content at the end of STM32 flash:

```bash
truncate -s %64 43362A2.bin
truncate -s %64 nvram.bin
ls -l 43362A2.bin
cat 43362A2.bin nvram.bin > fw.bin
st-flash --connect-under-reset write fw.bin 0x08040000
```

## License

This project is licensed under the MIT License. See the `LICENSES/` directory
for full licensing information.

## References

* The first version of this software was made after reading
  [jbentham's picowi brilliant blog](https://iosoft.blog/2022/12/06/picowi/).
  Thank you, [jbentham](https://github.com/jbentham)!
* [cyw43-driver](https://github.com/georgerobotics/cyw43-driver) used in
  `pico-sdk`.
