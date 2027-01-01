<!-- README model: https://github.com/deuskane/asylum-project/blob/main/doc/readme-model.md -->
[![Version](https://img.shields.io/github/v/tag/deuskane/asylum-communication-spi?filter=asylum-communication-SPI-*&label=version&color=blue)](https://github.com/deuskane/asylum-communication-spi/tags)
[![License](https://img.shields.io/github/license/deuskane/asylum-communication-spi)](LICENSE)

[![CI](https://github.com/deuskane/asylum-communication-spi/actions/workflows/ci.yml/badge.svg)](https://github.com/deuskane/asylum-communication-spi/actions/workflows/ci.yml)
[![lint](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-communication-spi%2Fbadges%2Flint.json)](https://github.com/deuskane/asylum-communication-spi/actions/workflows/ci.yml)
[![sim](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-communication-spi%2Fbadges%2Fsim.json)](https://github.com/deuskane/asylum-communication-spi/actions/workflows/ci.yml)
[![syn](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-communication-spi%2Fbadges%2Fsyn.json)](https://github.com/deuskane/asylum-communication-spi/actions/workflows/ci.yml)

# SPI master

**A small, readable SPI master in VHDL: single, dual, quad and octal lanes, command, TX and RX FIFOs, simulated with eight SPI memory models.**

Part of the [Asylum project](https://github.com/deuskane/asylum-project), a collection of small IP cores, written to be read and learned from.

## Table of Contents

1. [Overview](#overview)
2. [Features](#features)
3. [Block Diagram](#block-diagram)
4. [Getting Started](#getting-started)
5. [Hardware Interfaces](#hardware-interfaces)
6. [Configuration](#configuration)
7. [Resources](#resources)
8. [Theory of Operation](#theory-of-operation)
9. [Registers](#registers)
10. [Programmer's Guide](#programmers-guide)
11. [Design Verification](#design-verification)
12. [Dependencies and Related IPs](#dependencies-and-related-ips)
13. [License](#license)

## Overview

This IP connects software to one to four SPI devices, typically SPI NOR flashes. Software writes commands to a command FIFO: each one gives a number of bytes, a lane width, a direction, and whether CS# stays low. The bytes to send go through a TX FIFO and the received bytes through an RX FIFO. Software polls a status register, or uses the interrupt.

The protocol engine, without registers, is `spi_master`, which a design can use alone with valid/ready interfaces.

## Features

- SPI modes 0 to 3, MSB first
- Four chip selects, chosen by software
- Single, dual, quad or octal lanes, chosen by each command
- SCLK from `f_clk / 512` to `f_clk / 2`, set by a generic or by software
- Commands of 1 to 64 bytes; CS# can stay low from one command to the next
- Bursts: SCLK does not stop between two bytes when the FIFOs follow
- For flashes: WP# and HOLD# held high when they are not data lanes, minimum CS# high time
- Late sampling of the inputs, for slow pads or a fast SCLK
- Internal loopback, for self-test
- One interrupt output, 5 sources: state of the TX and RX FIFOs, end of the transaction
- Seven 8-bit registers on the SBI bus, with command, TX and RX FIFOs of configurable depth

## Block Diagram

![Block diagram of sbi_SPI](doc/SPI-Overview.png)

## Getting Started

Add `asylum:communication:SPI` to the `depend` list of your core (FuseSoC setup: [using an Asylum IP](https://github.com/deuskane/asylum-project/blob/main/doc/using-an-ip.md)), then instantiate `sbi_SPI`:

```vhdl
library asylum;
use     asylum.sbi_pkg.all;
use     asylum.spi_pkg.all;

  ins_spi : sbi_SPI
    generic map
    ( NAME                  => "SPI0"
     ,USER_DEFINE_PRESCALER => true
     ,PRESCALER_RATIO       => x"04"    -- 10 MHz SCLK with a 100 MHz clock
     ,DEPTH_CMD             => 4
     ,DEPTH_TX              => 4
     ,DEPTH_RX              => 4
     ,HANDLE_HOLD_WP        => true
    )
    port map
    ( clk_i     => clk
     ,arst_b_i  => arst_b
     ,sbi_ini_i => sbi_ini              -- 3 address bits, 8-bit data
     ,sbi_tgt_o => sbi_tgt
     ,sclk_o    => spi_sclk
     ,sclk_oe_o => open                 -- always 1
     ,cs_b_o    => spi_cs_b             -- 4 bits, one per slave
     ,cs_b_oe_o => open                 -- always 1
     ,io_o      => spi_io_out
     ,io_i      => spi_io_in
     ,io_oe_o   => spi_io_oe
     ,it_o      => spi_it
    );

  -- Tri-state pads of a quad flash: MOSI, MISO, WP#, HOLD#
  gen_spi_pads : for i in 0 to 3 generate
    spi_io_pad(i) <= spi_io_out(i) when spi_io_oe(i) = '1' else 'Z';
  end generate gen_spi_pads;
  spi_io_in <= "0000" & spi_io_pad;
```

## Hardware Interfaces

Top-level entity: **`sbi_SPI`** ([hdl/sbi_SPI.vhd](hdl/sbi_SPI.vhd)).

| Group | Name | Direction | Type | Description |
|-------|------|-----------|------|-------------|
| Clock, reset | `clk_i` | in | std_logic | Clock, the only clock of the IP |
| | `arst_b_i` | in | std_logic | Asynchronous reset, active low |
| Bus | `sbi_ini_i` | in | sbi_ini_t | SBI request: 3 address bits, 8-bit data |
| | `sbi_tgt_o` | out | sbi_tgt_t | SBI response |
| SPI | `sclk_o` | out | std_logic | SPI clock |
| | `cs_b_o` | out | std_logic_vector(3 downto 0) | Chip selects, active low, one per slave: see [Chip selects](#chip-selects) |
| | `sclk_oe_o` | out | std_logic | Output enable of SCLK, always 1 |
| | `cs_b_oe_o` | out | std_logic_vector(3 downto 0) | Output enables of the chip selects, always 1 |
| | `io_o` | out | std_logic_vector(7 downto 0) | Data lanes to the pads |
| | `io_i` | in | std_logic_vector(7 downto 0) | Data lanes from the pads. No synchronizer: see [Input timing](#input-timing) |
| | `io_oe_o` | out | std_logic_vector(7 downto 0) | One enable per lane. 1: drive the pad. 0: release it |
| Interrupt | `it_o` | out | std_logic | OR of the `isr` bits enabled in `imr`, active high, level |

Role of each lane:

| Lane | Single | Dual | Quad | Octal |
|------|--------|------|------|-------|
| 0 | MOSI (output) | data | data | data |
| 1 | MISO (input) | data | data | data |
| 2 | WP# | WP# | data | data |
| 3 | HOLD# | HOLD# | data | data |
| 4 to 7 | released | released | released | data |

The most significant bit is on the highest data lane. MOSI is released during the commands that send no byte, and while CS# is high. With `HANDLE_HOLD_WP = false`, WP# and HOLD# are released: they need a pull-up on the board.

### spi_master: SPI without registers

[hdl/spi_master.vhd](hdl/spi_master.vhd) holds the prescaler, the FSM and the shift registers. It has no registers and no FIFOs. `sbi_SPI` is built on it.

| Generic | Type | Default | Description |
|---------|------|---------|-------------|
| `PRESCALER_WIDTH` | integer | `8` | Width of `cfg_prescaler_ratio_i` |
| `HANDLE_HOLD_WP`, `CS_HIGH_MIN_CYCLES`, `RX_LATE_SAMPLE` | | | Same as `sbi_SPI` |

| Name | Direction | Description |
|------|-----------|-------------|
| `clk_i`, `arst_b_i` | in | Clock, asynchronous reset active low |
| `tx_tdata_i`, `tx_tvalid_i`, `tx_tready_o` | in, in, out | Byte to send |
| `rx_tdata_o`, `rx_tvalid_o`, `rx_tready_i` | out, out, in | Byte received |
| `cmd_tvalid_i`, `cmd_tready_o` | in, out | Command handshake |
| `cmd_nb_bytes_i` | in | Number of bytes - 1. The width is free |
| `cmd_size_i` | in | 2 bits. 0: single, 1: dual, 2: quad, 3: octal |
| `cmd_enable_tx_i`, `cmd_enable_rx_i` | in | 1: the command sends (`tx`) or receives (`rx`) bytes |
| `cmd_tlast_i` | in | 1: release CS# at the end of the command |
| `cmd_keep_i` | in | 1: the command is never a STOP. Default `'0'` |
| `cfg_cpol_i`, `cfg_cpha_i`, `cfg_loopback_i` | in | Same as the bits of the `cfg` register |
| `cfg_prescaler_ratio_i` | in | Half of the SCLK period - 1, in clock cycles |
| `busy_o` | out | 1: a command is running, or CS# is low |
| `cs_b_o`, `cs_b_oe_o` | out | One chip select (std_logic) and its output enable |
| `sclk_o`, `sclk_oe_o`, `io_o`, `io_i`, `io_oe_o` | | Same as `sbi_SPI` |

## Configuration

| Name | Type | Default | Description |
|------|------|---------|-------------|
| `NAME` | string | `""` | Instance name, visible in `sbi_tgt_o.info` |
| `USER_DEFINE_PRESCALER` | boolean | none | `true`: software can write the ratio. `false`: fixed to `PRESCALER_RATIO` |
| `PRESCALER_RATIO` | std_logic_vector(7 downto 0) | none | Prescaler ratio after reset: see [SCLK and CS#](#sclk-and-cs) |
| `DEPTH_CMD`, `DEPTH_TX`, `DEPTH_RX` | positive | `1` | Depths of the command, TX and RX FIFOs: a power of 2, 1 included |
| `HANDLE_HOLD_WP` | boolean | `false` | `true`: WP# and HOLD# are driven high, except during quad and octal commands |
| `CS_HIGH_MIN_CYCLES` | natural | `0` | Minimum CS# high time between two transactions, in clock cycles (tSHSL of the flash) |
| `RX_LATE_SAMPLE` | boolean | `false` | `true`: sample the inputs half a SCLK period later: see [Input timing](#input-timing) |
| `FILENAME_CMD`, `FILENAME_TX`, `FILENAME_RX` | string | `"dump_spi_cmd.txt"`, `"dump_spi_tx.txt"`, `"dump_spi_rx.txt"` | Simulation only: dump of the commands, of the sent and received bytes |

## Resources

**SkyWater sky130, version 4.0.0**

| Rule | Description | Objective | Area (µm²) | kGE | Fmax (MHz) |
|---|---|---|---|---|---|
| `syn_default` | `sbi_SPI` | speed<br>area | 6635<br>6417 | 1.77<br>1.71 | 535.3<br>317.1 |
| `syn_sim_basic` | `sbi_SPI`, `PRESCALER_RATIO = x"0F"`, `DEPTH_CMD = 4`, `DEPTH_TX = 8`, `DEPTH_RX = 8` | speed<br>area | 13214<br>12301 | 3.52<br>3.28 | 475.2<br>289.7 |
| `syn_sim_models` | `sbi_SPI`, `PRESCALER_RATIO = x"0F"`, `DEPTH_CMD = 4`, `DEPTH_TX = 4`, `DEPTH_RX = 4` | speed<br>area | 10239<br>9727 | 2.73<br>2.59 | 485.8<br>317.9 |
| `syn_fixed_prescaler` | `sbi_SPI`, `USER_DEFINE_PRESCALER = false`, `PRESCALER_RATIO = x"0F"` | speed<br>area | 6142<br>6023 | 1.64<br>1.60 | 493.3<br>418.8 |
| `syn_rx_late_sample` | `sbi_SPI`, `RX_LATE_SAMPLE = true` | speed<br>area | 6935<br>6810 | 1.85<br>1.81 | 468.9<br>391.0 |

**Lattice ECP5, version 4.0.0**

| Rule | Description | Objective | LUT4 | FF | CCU2C | LUTRAM | MUX | BRAM | DSP | Fmax (MHz) |
|---|---|---|---|---|---|---|---|---|---|---|
| `syn_default` | `sbi_SPI` | speed<br>area | 372<br>341 | 131<br>131 | 7<br>7 | 0<br>0 | 45<br>26 | 0<br>0 | 0<br>0 | 185.5<br>156.8 |
| `syn_sim_basic` | `sbi_SPI`, `PRESCALER_RATIO = x"0F"`, `DEPTH_CMD = 4`, `DEPTH_TX = 8`, `DEPTH_RX = 8` | speed<br>area | 425<br>376 | 123<br>123 | 7<br>7 | 6<br>6 | 59<br>24 | 0<br>0 | 0<br>0 | 160.2<br>138.6 |
| `syn_sim_models` | `sbi_SPI`, `PRESCALER_RATIO = x"0F"`, `DEPTH_CMD = 4`, `DEPTH_TX = 4`, `DEPTH_RX = 4` | speed<br>area | 417<br>367 | 119<br>119 | 7<br>7 | 6<br>6 | 60<br>24 | 0<br>0 | 0<br>0 | 156.5<br>151.8 |
| `syn_fixed_prescaler` | `sbi_SPI`, `USER_DEFINE_PRESCALER = false`, `PRESCALER_RATIO = x"0F"` | speed<br>area | 340<br>320 | 123<br>123 | 7<br>7 | 0<br>0 | 36<br>23 | 0<br>0 | 0<br>0 | 187.5<br>145.1 |
| `syn_rx_late_sample` | `sbi_SPI`, `RX_LATE_SAMPLE = true` | speed<br>area | 380<br>365 | 142<br>142 | 7<br>7 | 0<br>0 | 41<br>26 | 0<br>0 | 0<br>0 | 182.1<br>146.1 |

[How the figures are measured](https://github.com/deuskane/asylum-project/blob/main/doc/resources.md). When a row does not give them, `USER_DEFINE_PRESCALER = true` and `PRESCALER_RATIO = x"00"`. On ECP5, a FIFO deeper than 1 is in LUTRAM; every other FIFO is in flip-flops.

## Theory of Operation

| File | Unit | Role |
|------|------|------|
| [hdl/sbi_SPI.vhd](hdl/sbi_SPI.vhd) | `sbi_SPI` | Top level: register bank, command decoder, `spi_master`, chip selects, interrupt |
| [hdl/spi_master.vhd](hdl/spi_master.vhd) | `spi_master` | Protocol engine: prescaler, FSM, shift registers |
| [hdl/spi_pkg.vhd](hdl/spi_pkg.vhd) | `spi_pkg` | Components, lane numbers (`SPI_IO_MOSI`, `SPI_IO_MISO`, `SPI_IO_WP_B`, `SPI_IO_HOLD_B`) |
| `hdl/csr/SPI_csr.vhd` | `SPI_registers` | Register bank and FIFOs, generated by regtool from [hdl/csr/SPI.hjson](hdl/csr/SPI.hjson) |

### Data path

A write to `data` pushes a byte into the TX FIFO; a read pops a byte from the RX FIFO. A write to `cmd` pushes a command into the command FIFO. These accesses are **blocking**: they hold the bus until the FIFO has room or a byte.

The master stops, with CS# low, when it has no byte to send or no room for a received byte. No byte is lost.

### Commands

![Flash read: three commands in one transaction](doc/SPI-flash-read.svg)

A transaction is the time when CS# is low. It is made of one or more commands:

- **CONFIG** (`cmd.cfg = 0`) transfers 1 to 4 bytes. It gives the lane width (`size`) and the directions (`enable_tx`, `enable_rx`).
- **KEEP** (`cmd.cfg = 1`) transfers 1 to 64 bytes, with the lane width and the directions of the last CONFIG command.
- `last = 1` releases CS# after the last byte. With `last = 0`, CS# stays low and the next command continues the transaction.
- **Dummy bytes**: with both directions at 0, SCLK runs and the data lanes are released. A dummy byte lasts 8, 4, 2 or 1 SCLK cycles in single, dual, quad or octal.
- **STOP**: a CONFIG command with `last = 1` and both directions at 0 releases CS# and transfers nothing.
- **Full duplex** (both directions at 1) is for the single mode only. In the other modes, the two directions share the same lanes.

> [!IMPORTANT]
> A STOP is also a CONFIG command. After a STOP, a reset or `cfg.spi_enable = 0`, send a CONFIG command before a KEEP: otherwise the KEEP only transfers dummy bytes.

### spi_master FSM

![FSM of spi_master](doc/SPI-FSM.png)

START sets CS# low and enables the lanes, then waits for a byte to send if the command needs one. TRANSFER continues with the next byte when it is ready (burst). Otherwise SCLK stops: POSTAMBLE gives the received byte to the RX FIFO, and waits if it is full.

### SCLK and CS#

![SPI modes](doc/SPI-modes.svg)

- SCLK frequency: `f_sclk = f_clk / (2 x (ratio + 1))`. With a 100 MHz clock, `ratio = 4` gives 10 MHz.
- **Burst**: SCLK does not stop between two bytes of a command, nor between a command and a KEEP. A byte takes 8 SCLK periods in single, 4 in dual, 2 in quad and 1 in octal.
- A burst continues if, at the last SCLK edge of a byte, the next byte to send is in the TX FIFO, the received byte has room, and the KEEP is in the command FIFO. Otherwise SCLK stops, with CS# low, for at least one period, and up to 3 when `ratio` is below 3.
- SCLK always stops before a CONFIG command. It also stops between some bytes received in octal with CPHA = 1, `ratio = 0` and `RX_LATE_SAMPLE = true`.
- CS# falls at least half a SCLK period before the first SCLK edge, and rises at least half a period after the last one.
- Between two transactions, CS# stays high for at least one SCLK period, and at least `CS_HIGH_MIN_CYCLES` clock cycles. For example, a tSHSL of 100 ns at 50 MHz needs 5 cycles.

### Chip selects

`cfg.cs` gives the number of the CS# used by the transactions, 0 to 3. The others stay high. The slaves share SCLK and the data lanes, and each one can have its own SPI mode and its own `ratio`.

`cs` applies at once, not at the next command: change it only when `status.busy = 0`, when every CS# is high.

### Input timing

The slave changes its outputs on one SCLK edge, and the IP samples them on a later one. The round trip must fit in between: SCLK output and pad, output valid time of the slave (tV), input pad, routing and setup time.

| `RX_LATE_SAMPLE` | Sampling edge | Maximum round trip | `ratio = 0` at 50 MHz |
|------------------|---------------|--------------------|-----------------------|
| `false` | Sampling edge of the SPI mode | `(ratio + 1) x T_clk` | 20 ns |
| `true` | Next SCLK edge, half a period later | `2 x (ratio + 1) x T_clk` | 40 ns |

With `RX_LATE_SAMPLE = true`, `io_i` goes first through input registers: place them in the IO cells. Constrain `io_i` with an input delay relative to SCLK, then use the smallest `ratio` that fits. `sclk_o` comes from a register through a XOR gate (CPOL).

### Enable, abort and loopback

`cfg.spi_enable = 0` holds `spi_master` in reset. A transfer in progress is aborted: CS# goes high and SCLK goes to CPOL. The commands and TX bytes in the FIFOs, or written while disabled, are dropped, one per clock cycle. The bytes in the RX FIFO stay, but the received bytes that wait for room in the RX FIFO (2 at most) are lost.

`cfg.loopback = 1` connects MOSI to MISO inside the IP, in single mode only. CS#, SCLK and MOSI still move on the pads.

### Interrupts

| Bit | Source | Kind |
|-----|--------|------|
| 0 | TX FIFO empty | level |
| 1 | TX FIFO full | level |
| 2 | RX FIFO not empty | level |
| 3 | RX FIFO full | level |
| 4 | End of the transaction: `status.busy` goes from 1 to 0 | event |

An active source sets its `isr` bit, even when masked. `it_o = OR(isr and imr)`. Software clears a bit by writing 1. The bit of a level stays set while its source is active.

TX FIFO empty rises when the last byte leaves the FIFO, before it is sent: an interrupt handler can write the next bytes in time, and masks this bit when it has nothing to send.

The end of the transaction comes when CS# is high and no command is pending: once for several transactions queued back to back. An abort also sets this bit.

## Registers

Seven 8-bit registers: `isr` (0x0), `imr` (0x1), `data` (0x2), `cmd` (0x3, write), `status` (0x3, read), `cfg` (0x4), `prescaler` (0x5). `prescaler` exists only with `USER_DEFINE_PRESCALER = true`. After reset, `cfg` is 0: the IP is disabled, in mode 0.

- Documentation: **[hdl/csr/SPI_csr.md](hdl/csr/SPI_csr.md)**
- C header: [hdl/csr/SPI_csr.h](hdl/csr/SPI_csr.h)
- Source: [hdl/csr/SPI.hjson](hdl/csr/SPI.hjson)

## Programmer's Guide

Initialization:

1. Write `cfg` with `spi_enable = 0`, the mode (`cpol`, `cpha`, `loopback`) and the slave (`cs`): SCLK goes to its idle level. Wait `max(DEPTH_CMD, DEPTH_TX)` clock cycles if the FIFOs may hold old commands or bytes.
2. Write `prescaler`: see [SCLK and CS#](#sclk-and-cs).
3. Write `cfg` again, with `spi_enable = 1`.
4. To use the interrupt, write `isr = 0x1F` to clear the old events, then `imr`.

Transfer:

1. For each command, write it to `cmd`, then write the bytes it sends to `data`.
2. Read each received byte from `data` when `status.rx_empty = 0`.
3. Wait for `status.busy = 0`: every command is done and CS# is high.

With the interrupt, unmask bit 2 of `imr` for step 2 and bit 4 for step 3. In the handler, for bit 2, read `data` until `status.rx_empty = 1`, then clear the bit. For bit 4, clear the bit first, then start the next transfer.

Change `cfg` and `prescaler` only when `status.busy = 0` and every received byte is read. To change slave, write `cs` and the mode of the new slave in one write to `cfg`: `spi_enable` can stay at 1.

To abort a transfer, first clear `spi_enable` without any other change in `cfg`: a new `cs` in the same write can make a short pulse on another CS#. Then start again from step 1 of the initialization, and read `data` until `status.rx_empty = 1`.

| `cmd` | Command, for n bytes |
|-------|----------------------|
| `0x20 + n - 1` | CONFIG, send 1 to 4 bytes |
| `0x10 + n - 1` | CONFIG, receive 1 to 4 bytes |
| `0x30 + n - 1` | CONFIG, send and receive 1 to 4 bytes |
| `0x00 + n - 1` | CONFIG, 1 to 4 dummy bytes |
| `0x80 + n - 1` | KEEP, 1 to 64 bytes |
| `0x40` | STOP |

Add `0x40` to release CS# after the command. A CONFIG command of dummy bytes cannot release CS#: with `0x40`, it is a STOP. For a CONFIG command, add `0x04` for dual, `0x08` for quad or `0x0C` for octal.

> [!WARNING]
> A read of an empty RX FIFO, or a write to a full TX or command FIFO, holds the bus, and the CPU, until the SPI master moves. `status` never blocks: read `data` only when `rx_empty = 0`, write `data` only when `tx_full = 0`, and write `cmd` only when `cmd_full = 0`.

Software can also write ahead without polling, within these limits. Beyond them, the access may never complete:

- at most `DEPTH_TX` bytes before their command, and `DEPTH_CMD + 1` commands before their bytes are written or read;
- at most `DEPTH_TX + DEPTH_RX + 2` bytes of a full-duplex transfer before the first read of `data`. For a longer one, alternate the writes and the reads.

### Example

```c
#include <stdint.h>
#include "SPI_csr.h"

#define SPI_BASE ((uintptr_t)0x40000000u)   // example base address: use the address map of your SoC

static inline void reg_wr(uintptr_t base, uint32_t offset, uint8_t data)
{
  *(volatile uint8_t *)(base + offset) = data;
}

static inline uint8_t reg_rd(uintptr_t base, uint32_t offset)
{
  return *(volatile uint8_t *)(base + offset);
}

static inline void spi_wr(uint32_t offset, uint8_t data)
{
  reg_wr(SPI_BASE, offset, data);
}

static inline uint8_t spi_rd(uint32_t offset)
{
  return reg_rd(SPI_BASE, offset);
}

// Mode 0, CS# 0, f_sclk = f_clk / (2 * (ratio + 1))
void spi_init(uint8_t ratio)
{
  spi_wr(SPI_CFG, 0);
  spi_wr(SPI_PRESCALER, ratio);
  spi_wr(SPI_CFG, 1 << SPI_CFG_SPI_ENABLE);
}

// Read n bytes (1 to 65) of an SPI NOR flash, from a 24-bit address
void spi_flash_read(uint32_t addr, uint8_t *buf, int n)
{
  // Send 4 bytes: READ (0x03) and the address. CS# stays low
  spi_wr(SPI_CMD, SPI_CMD_ENABLE_TX_ENABLE_RAW | (4 - 1));
  spi_wr(SPI_DATA, 0x03);
  spi_wr(SPI_DATA, (uint8_t)(addr >> 16));
  spi_wr(SPI_DATA, (uint8_t)(addr >> 8));
  spi_wr(SPI_DATA, (uint8_t)addr);

  // Receive 1 byte (CONFIG), then the n - 1 others (KEEP). The last command releases CS#
  spi_wr(SPI_CMD, SPI_CMD_ENABLE_RX_ENABLE_RAW | (n == 1 ? SPI_CMD_LAST_ENABLE_RAW : 0));
  if (n > 1)
    spi_wr(SPI_CMD, SPI_CMD_CFG_KEEP_RAW | SPI_CMD_LAST_ENABLE_RAW | (n - 2));

  for (int i = 0; i < n; i++) {
    while (spi_rd(SPI_STATUS) & (1 << SPI_STATUS_RX_EMPTY))
      ;
    buf[i] = spi_rd(SPI_DATA);
  }
}
```

## Design Verification

[sim/basic/tb_SPI.vhd](sim/basic/tb_SPI.vhd) tests `sbi_SPI` with the SBI BFM and an SPI slave model, which checks MOSI and SCLK and drives MISO or the data lanes. The testbench checks all the time that the other CS# stay high. `sim_basic_<name>` runs with FIFO depths 4 / 8 / 8 (command / TX / RX). `sim_basic_late` runs every scenario with `RX_LATE_SAMPLE = true` and a slave output valid time of 25 ns, longer than half a SCLK period at `ratio = 0`. `sim_depth1_<name>` runs with FIFOs of depth 1, without `dual`, `quad`, `loopback`, `chip_select` and `it_mask`; `burst` is then in single only.

Scenarios of `tb_SPI`. `single` to `stall` run in the 4 SPI modes, with a different `ratio` for each mode (0, 1, 2, 5), or with `ratio` 0 and 1 in each mode for `burst` and `stall`:

| Scenario | Checks |
|----------|--------|
| `reset_values` | Reset values of the registers; CS# high, SCLK low, data lanes released, no interrupt |
| `single` | Full duplex, 1 and 4 bytes: MOSI, MISO, SCLK period and half period |
| `dual` | 3 bytes sent, then 3 bytes received, on 2 lanes |
| `quad` | 4 bytes sent, then 4 bytes received, on 4 lanes |
| `stop` | CS# low and SCLK idle after commands without `last`, then a STOP |
| `cs_high` | CS# high time between two transactions queued back to back, the second one started by a KEEP |
| `burst` | SCLK does not stop in a transaction of 8 bytes (CONFIG, then KEEP), sent or received, on 1, 2, 4 and 8 lanes |
| `stall` | RX FIFO full, then TX FIFO empty, in a burst: SCLK stops, no byte is lost, on 1, 2, 4 and 8 lanes |
| `keep` | KEEP command of 9 bytes; a dummy KEEP with `last` is not a STOP |
| `loopback` | The received bytes are the sent bytes |
| `chip_select` | One transaction on each CS#, each slave with its SPI mode; `cs` and the mode change in one write, with `spi_enable = 1`. Then an abort on CS# 3 |
| `disable` | `spi_enable = 0` during a transaction: abort; commands and TX bytes written while disabled are dropped |
| `status` | FIFO flags and `busy`; master stopped by an empty TX FIFO (`sim_depth1_status` only), then by a full RX FIFO |
| `it_fifo` | Bits 0 to 3 of `isr` follow the TX and RX FIFOs; a level cannot be cleared while it is active |
| `it_done` | One event, at the end: after two commands, after two queued transactions, and after an abort with a command in the FIFO |
| `it_mask` | `imr` masks `it_o` but not `isr`; each source alone; each `isr` bit is cleared alone |

[sim/models/tb_SPI.vhd](sim/models/tb_SPI.vhd) connects `sbi_SPI` to a memory model of [models/](models/) (6 flash, 2 F-RAM), with `HANDLE_HOLD_WP = true`, and drives it with the SBI BFM. It also checks that WP# and HOLD# are high while CS# is high. `sim_s25fl512s_<name>` runs every scenario with the `s25fl512s` model. `sim_<model>` runs `read` and `fast_read` with `at25df161`, `cy15b104qs`, `cy15v104qs`, `m25p40`, `m45pe80`, `s25fl064p` and `s35hl256t`.

Scenarios of the memory models. `read` runs with `ratio = 2`, the others with `ratio = 0`:

| Scenario | Checks |
|----------|--------|
| `read` | Read (0x03), 4 bytes |
| `fast_read` | Fast Read (0x0B), 16 bytes |
| `dual_read` | Dual Output Read (0x3B): data on 2 lanes |
| `dual_io_read` | Dual I/O Read (0xBB): address and data on 2 lanes |
| `quad_read` | Quad enable of the flash, then Quad Output Read (0x6B): data on 4 lanes |
| `quad_io_read` | Quad enable, then Quad I/O Read (0xEB): address and data on 4 lanes |
| `quad_io_read_cont` | Quad I/O Read in continuous mode: a second read without opcode |

Not simulated: `USER_DEFINE_PRESCALER = false`, covered by the `lint_ghdl_synth_*` and `syn_*` targets only; the drop of the bytes that wait in the TX FIFO at an abort. `tb_SPI` was checked with RTL mutants: see [sim/README.md](sim/README.md). How to run the targets or a list of scenarios, and the CI: [verification flow](https://github.com/deuskane/asylum-project/blob/main/doc/verification.md).

## Dependencies and Related IPs

| Core | Repository | Purpose |
|------|------------|---------|
| `asylum:utils:generators` (>= 2.12.0) | [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators) | regtool and CSR blocks (`csr_reg`, `csr_ext`, `csr_fifo`); `ghdl_synth` and `yosys_synth` for the lint and syn targets |
| `asylum:utils:pkg` (>= 1.10.0 for the testbenches) | [asylum-utils-pkg](https://github.com/deuskane/asylum-utils-pkg) | `sbi_pkg`, `math_pkg`, `string_pkg` |
| `asylum:system:GIC` (>= 3.0.0) | [asylum-system-gic](https://github.com/deuskane/asylum-system-gic) | `GIC_core`: `isr`, `imr`, `it_o` |
| `asylum:target:techmap` | [asylum-target-techmap](https://github.com/deuskane/asylum-target-techmap) | `iobuf` pads of the flash model testbench |
| `fmf:memory:flash_nor` | [SPI_models.core](SPI_models.core), in this repository | SPI flash and F-RAM models |
| `bitvis:verification:uvvm` | [UVVM](https://github.com/UVVM/UVVM) | Verification library, SBI BFM |

Used by [PicoSoC](https://github.com/deuskane/asylum-soc-picosoc). Other communication IPs: [I2C](https://github.com/deuskane/asylum-communication-i2c), [UART](https://github.com/deuskane/asylum-communication-uart). All the IPs: [asylum-project](https://github.com/deuskane/asylum-project).

## License

Apache License 2.0, see [LICENSE](LICENSE).

Exception: the SPI memory models in [models/](models/) come from the [Free Model Foundry](https://www.freemodelfoundry.com) and keep their own license, GPL-2.0 (see the header of each file). Only the flash model testbench uses them: they are not part of the IP.
