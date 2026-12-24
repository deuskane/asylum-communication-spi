# Mutation testing of the SPI testbench

`tb_SPI` ([basic/tb_SPI.vhd](basic/tb_SPI.vhd)) was checked by mutation: a small change of the RTL
(a mutant) must make at least one scenario fail. Each scenario was run alone.

## Table of Contents

1. [Mutants of the FIFO depth 1](#mutants-of-the-fifo-depth-1)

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
