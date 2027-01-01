# Mutation testing of the SPI testbench

`tb_SPI` ([basic/tb_SPI.vhd](basic/tb_SPI.vhd)) was checked by mutation: a small change of the RTL
(a mutant) must make at least one scenario fail. Each scenario was run alone.

## Table of Contents

1. [Mutants of the FIFO depth 1](#mutants-of-the-fifo-depth-1)
2. [Mutants of the burst](#mutants-of-the-burst)
3. [Mutants of the interrupt](#mutants-of-the-interrupt)
4. [Mutants of the chip selects](#mutants-of-the-chip-selects)

## Mutants of the FIFO depth 1

No `sim_basic_*` target kills these 4 mutants: this is why the `sim_depth1_*` targets exist.

| Mutant | Killed by |
|--------|-----------|
| `spi_master` does not wait for a TX byte after the first byte of a command | `sim_depth1_single`, `_status` |
| `status.cmd_full` stuck at 0 | `sim_depth1_status` |
| `fifo_sync` of depth 1 never empty nor full | The 7 `sim_depth1_*` targets |
| `fifo_sync` of depth 1 never full | `sim_depth1_cs_high`, `_keep`, `_stop`, `_status` |

`fifo_sync` ([asylum-component-fifo](https://github.com/deuskane/asylum-component-fifo)) is the
FIFO of `data` and `cmd`.

## Mutants of the burst

Mutants of the decision to start the next byte without stopping SCLK, in `spi_master`. Targets run:
`sim_basic_burst`, `_stall`, `_stop`, `_keep`, `_cs_high`, `_late`, `sim_depth1_burst`, `_stall` and
`sim_s25fl512s_dual_io_read`. `sim_basic_late` runs every scenario with `RX_LATE_SAMPLE = true`.

| Mutant | Killed by |
|--------|-----------|
| Never a burst | `sim_basic_burst`, `_late`, `sim_depth1_burst` |
| No burst from a command to a KEEP | `sim_basic_burst`, `_late`, `sim_depth1_burst` |
| Burst without a byte to send | `sim_basic_stall`, `_late`, `sim_depth1_stall` |
| Burst without room for the received byte | `sim_basic_stall`, `_late`, `sim_depth1_stall` |
| Burst while the previous received byte waits in the shift register | `sim_basic_late` |
| Burst from a command to a CONFIG | `sim_s25fl512s_dual_io_read` |
| Burst after a command with `last` | `sim_basic_cs_high`, `_late` |
| Burst without a command in the command FIFO | `sim_basic_stop`, `_late`, `sim_s25fl512s_dual_io_read` |
| `last` of the KEEP ignored | `sim_basic_burst`, `_stall`, `_keep`, `_late`, `sim_depth1_burst`, `_stall` |
| Late sampling: received byte pushed without its last bits | `sim_basic_late` |

## Mutants of the interrupt

Mutants of `isr`, `imr` and `it_o`, in `sbi_SPI`. Targets run: `sim_basic_it_fifo`, `_it_done`,
`_it_mask`, `sim_depth1_it_fifo` and `_it_done`.

| Mutant | Killed by |
|--------|-----------|
| End of the transaction: level instead of event | The 5 targets |
| End of the transaction: at the start instead of the end | `sim_basic_it_done`, `sim_depth1_it_done` |
| End of the transaction: never | `sim_basic_it_done`, `_it_mask`, `sim_depth1_it_done` |
| End of the transaction: pending commands ignored | `sim_basic_it_done`, `sim_depth1_it_done` |
| End of the transaction: lost at an abort with a command in the FIFO | `sim_basic_it_done`, `sim_depth1_it_done` |
| TX FIFO empty and full swapped | The 5 targets |
| TX FIFO empty from the command FIFO | `sim_basic_it_fifo`, `sim_depth1_it_fifo` |
| TX FIFO full stuck at 0 | `sim_basic_it_fifo`, `_it_mask`, `sim_depth1_it_fifo` |
| RX FIFO not empty inverted | The 5 targets |
| RX FIFO not empty and full swapped | `sim_basic_it_fifo` |
| RX FIFO full stuck at 0 | `sim_basic_it_fifo`, `_it_mask`, `sim_depth1_it_fifo` |
| `imr` ignored | The 5 targets |
| One bit of `imr` enables every source | The 5 targets |
| `it_o` from the sources instead of `isr` | `sim_basic_it_done`, `_it_mask`, `sim_depth1_it_fifo`, `_it_done` |
| `isr` recorded only when unmasked | The 5 targets |

## Mutants of the chip selects

Mutants of `cs_b_o` and `cs_b_oe_o`, in `sbi_SPI`. Targets run: `sim_basic_chip_select`, `_single`,
`_disable`, `_reset_values`, `_late` and `sim_m25p40`.

| Mutant | Killed by |
|--------|-----------|
| Every CS# follows `spi_master` | `sim_basic_chip_select`, `_single`, `_disable`, `_late` |
| `cfg.cs` ignored: always CS# 0 | `sim_basic_chip_select`, `_late` |
| The two bits of `cfg.cs` swapped | `sim_basic_chip_select`, `_late` |
| Bit 0 of `cfg.cs` ignored | `sim_basic_chip_select`, `_late` |
| Bit 1 of `cfg.cs` ignored | `sim_basic_chip_select`, `_late` |
| CS# 3 never low | `sim_basic_chip_select`, `_late` |
| The other CS# low instead of high | The 5 `sim_basic_*` targets |
| Output enable of the selected CS# only | `sim_basic_chip_select`, `_disable`, `_reset_values`, `_late` |
