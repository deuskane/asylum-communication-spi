-------------------------------------------------------------------------------
-- Title      : tb_SPI_cmd_pkg
-- Project    : SPI
-------------------------------------------------------------------------------
-- File       : tb_SPI_cmd_pkg.vhd
-- Author     : mrosiere
-------------------------------------------------------------------------------
-- Description: Scenarios keep, loopback, chip_select and status of tb_SPI,
--              each one from reset :
--              * keep        : KEEP command mode (6-bit nb_bytes), a KEEP
--                              command with last is not a STOP
--              * loopback    : MISO = MOSI inside spi_master
--              * chip_select : one slave per CS#, each one with its SPI mode
--              * status      : FIFO flags and busy, master waiting for a TX
--                              byte (DEPTH_TX < 4), master stalled by a full
--                              RX FIFO
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-11-20  1.0      mrosiere Created (split of tb_SPI)
-- 2026-11-20  1.1      mrosiere status : wait long enough to see the master
--                               stalled by the full RX FIFO
-- 2026-12-07  1.2      mrosiere status : FIFO depths depth_cmd / depth_tx /
--                               depth_rx (TX FIFO full after depth_tx bytes,
--                               master waiting for a TX byte, RX FIFO full
--                               after depth_rx + 2 bytes)
-- 2027-01-01  1.3      mrosiere chip_select
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

library bitvis_vip_sbi;
use     bitvis_vip_sbi.sbi_bfm_pkg.all;

library asylum;
use     asylum.SPI_csr_pkg.all;

library work;
use     work.tb_SPI_bfm_pkg.all;

package tb_SPI_cmd_pkg is

  -- KEEP command mode : nb_bytes on 6 bits, enable_rx/tx of the previous
  -- command; a dummy KEEP command with last is not decoded as a STOP
  procedure test_keep
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    );

  -- Loopback : the RX bytes are the TX bytes (MISO = MOSI inside spi_master)
  procedure test_loopback
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    );

  -- cfg.cs : one transaction on each CS#, each slave with its own SPI mode.
  -- One write to cfg, without spi_enable = 0, changes cs and the mode. Then an
  -- abort on CS# 3. p_cs_others (tb_SPI) checks the other CS# all the time
  procedure test_chip_select
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    );

  -- Status register : FIFO flags and busy; the master waits (busy) for a TX
  -- byte (depth_tx < 4) and while the RX FIFO is full. Needs depth_tx <= 8
  procedure test_status
    (constant depth_cmd : in    positive
    ;constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    );

end package tb_SPI_cmd_pkg;

package body tb_SPI_cmd_pkg is

  procedure test_keep
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
  begin
    configure('0', '0', 1, '0', clk, sbi_if, tb_req, pads);
    slave_setup(1, true, 1, tb_req);
    -- CONFIG : TX single 1 byte (not last), KEEP : same config, 9 bytes (nb_bytes[5:0] = 8), last
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, false, 1), "CONFIG command TX single 1 byte", clk, sbi_if);
    write_reg(SPI_CMD, SPI_CMD_CFG_KEEP_RAW or SPI_CMD_LAST_ENABLE_RAW or "00001000", "KEEP command 9 bytes (nb_bytes=8), last", clk, sbi_if);
    for i in 0 to 9 loop
      write_reg(SPI_DATA, pattern(1, i), "TX byte " & to_string(i), clk, sbi_if);
    end loop;
    wait_end_of_transaction(v_nb_trans, "KEEP mode", tb_rsp, pads);
    check_value(tb_rsp.slave_nb_bytes, 10, ERROR, "KEEP mode : 1 + 9 bytes in the transaction", C_TB_SCOPE);
    check_mosi(10, 1, 0, "KEEP mode", tb_rsp);

    -- CONFIG dummy (enable_tx = enable_rx = 0) 1 byte, then KEEP 3 bytes with last :
    -- the KEEP command must not be decoded as a STOP
    slave_setup(1, false, 2, tb_req);
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, false, false, false, 1), "CONFIG command dummy 1 byte", clk, sbi_if);
    write_reg(SPI_CMD, SPI_CMD_CFG_KEEP_RAW or SPI_CMD_LAST_ENABLE_RAW or "00000010", "KEEP command dummy 3 bytes (nb_bytes=2), last", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "KEEP dummy with last", tb_rsp, pads);
    check_value(tb_rsp.slave_nb_bytes, 4, ERROR, "KEEP dummy with last : 1 + 3 dummy bytes (not a STOP)", C_TB_SCOPE);
  end procedure;

  procedure test_loopback
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
  begin
    configure('0', '1', 0, '1', clk, sbi_if, tb_req, pads);
    slave_setup(1, false, 1, tb_req);
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, true, true, 3), "Loopback command TX/RX 3 bytes", clk, sbi_if);
    for i in 0 to 2 loop
      write_reg(SPI_DATA, pattern(1, i), "Loopback TX byte " & to_string(i), clk, sbi_if);
    end loop;
    for i in 0 to 2 loop
      check_reg(SPI_DATA, pattern(1, i), "Loopback RX byte " & to_string(i), clk, sbi_if);
    end loop;
    wait_end_of_transaction(v_nb_trans, "Loopback", tb_rsp, pads);
  end procedure;

  procedure test_chip_select
    (signal   clk      : in    std_logic
    ;signal   sbi_if   : inout t_sbi_if
    ;signal   tb_req   : inout tb_req_t
    ;signal   tb_rsp   : in    tb_rsp_t
    ;signal   pads     : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
    variable v_num      : std_logic_vector(1 downto 0);  -- CS#, and SPI mode of its slave
    variable v_cfg      : std_logic_vector(7 downto 0);
    variable v_cs_b     : std_logic_vector(3 downto 0);
  begin
    configure('0', '0', 1, '0', clk, sbi_if, tb_req, pads);
    for cs in 0 to 3 loop
      v_num      := std_logic_vector(to_unsigned(cs, 2));
      v_cfg      := "00" & v_num & '0' & v_num(0) & v_num(1) & '1';
      v_cs_b     := "1111";
      v_cs_b(cs) := '0';
      tb_req.slave_cs   <= cs;
      tb_req.slave_cpol <= v_num(1);
      tb_req.slave_cpha <= v_num(0);
      write_reg(SPI_CFG, v_cfg, "Select CS# " & to_string(cs) & ", SPI mode " & to_string(cs), clk, sbi_if);
      check_reg(SPI_CFG, v_cfg, "Read back cfg", clk, sbi_if);
      check_value(pads.cs_b_o, "1111", ERROR, "CS# " & to_string(cs) & " selected : no CS# low", C_TB_SCOPE);

      -- Full duplex, 2 commands of 1 byte : CS# stays low between them
      slave_setup(1, true, cs, tb_req);
      write_reg(SPI_CMD , cmd(SPI_CMD_SIZE_SINGLE_RAW, true, true, false, 1), "CONFIG command TX/RX 1 byte, not last", clk, sbi_if);
      write_reg(SPI_DATA, pattern(cs    , 0), "TX byte 0", clk, sbi_if);
      check_reg(SPI_DATA, pattern(cs+100, 0), "RX byte 0", clk, sbi_if);
      check_value(pads.cs_b_o, v_cs_b, ERROR, "Transaction open : only CS# " & to_string(cs) & " low", C_TB_SCOPE);
      write_reg(SPI_CMD , SPI_CMD_CFG_KEEP_RAW or SPI_CMD_LAST_ENABLE_RAW, "KEEP command 1 byte, last", clk, sbi_if);
      write_reg(SPI_DATA, pattern(cs    , 1), "TX byte 1", clk, sbi_if);
      check_reg(SPI_DATA, pattern(cs+100, 1), "RX byte 1", clk, sbi_if);
      wait_end_of_transaction(v_nb_trans, "CS# " & to_string(cs), tb_rsp, pads);
      check_value(tb_rsp.slave_nb_bytes, 2, ERROR, "CS# " & to_string(cs) & " : 2 bytes in the transaction", C_TB_SCOPE);
      check_mosi(2, cs, 0, "CS# " & to_string(cs), tb_rsp);
      check_value(pads.cs_b_o, "1111", ERROR, "End of the transaction : no CS# low", C_TB_SCOPE);
      poll_status(x"40", x"00", "Not busy : cfg can change", clk, sbi_if);
    end loop;

    -- Abort : spi_enable = 0, the other fields of cfg do not change
    write_reg(SPI_CMD , cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, false, 1), "Command TX 1 byte, not last", clk, sbi_if);
    write_reg(SPI_DATA, pattern(5, 0), "TX byte 0", clk, sbi_if);
    cycles(100, clk);
    check_value(pads.cs_b_o, "0111", ERROR, "Transaction open : only CS# 3 low", C_TB_SCOPE);
    write_reg(SPI_CFG, v_cfg(7 downto 1) & '0', "Disable SPI : abort", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "Abort on CS# 3", tb_rsp, pads);
    check_value(pads.cs_b_o , "1111", ERROR, "Abort : no CS# low"     , C_TB_SCOPE);
    check_value(pads.cs_b_oe, "1111", ERROR, "Abort : 4 CS pads enabled", C_TB_SCOPE);
  end procedure;

  procedure test_status
    (constant depth_cmd : in    positive
    ;constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    ) is
    constant C_RATIO    : natural := 1;
    constant C_NB_TX    : natural := 8;           -- 2 commands of 4 TX bytes
    constant C_NB_RX    : natural := depth_rx+2;  -- RX FIFO full, 1 byte held by the master, 1 byte waiting
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
    variable v_nb       : natural;
    variable v_status   : std_logic_vector(7 downto 0);
  begin
    if depth_tx > C_NB_TX
    then
      alert(TB_ERROR, "status : needs DEPTH_TX <= " & to_string(C_NB_TX), C_TB_SCOPE);
    end if;
    configure('0', '0', C_RATIO, '0', clk, sbi_if, tb_req, pads);
    check_reg(SPI_STATUS, x"15", "Status idle (tx_empty, rx_empty, cmd_empty)", clk, sbi_if);

    -- TX FIFO full without command : not busy, the next write to data would
    -- block (seen through tx_full, without blocking the bus)
    slave_setup(1, false, 1, tb_req);
    for i in 0 to depth_tx-1 loop
      write_reg(SPI_DATA, pattern(1, i), "Status : TX byte " & to_string(i), clk, sbi_if);
    end loop;
    check_reg(SPI_STATUS, x"16", "Status TX FIFO full (tx_full, rx_empty, cmd_empty), not busy", clk, sbi_if);
    -- 2 commands of 4 bytes : busy until CS# is released
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, false, 4), "Status : command TX 4 bytes, not last", clk, sbi_if);
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, true , 4), "Status : command TX 4 bytes, last", clk, sbi_if);
    -- Fewer bytes than the 1st command : the master waits for the next byte
    -- with CS# active, the 2nd command waits in the command FIFO (full at
    -- DEPTH_CMD = 1); then the other bytes, each one as the FIFO has room
    if depth_tx < 4
    then
      v_status := x"45";  -- tx_empty, rx_empty, busy
      if depth_cmd = 1
      then
        v_status := x"65";  -- and cmd_full
      end if;
      cycles(100*(C_RATIO+1), clk);
      check_reg(SPI_STATUS, v_status, "Status master waiting for TX byte " & to_string(depth_tx) & ", 2nd command in the command FIFO", clk, sbi_if);
      check_value(pads.cs_b, '0', ERROR, "Status master waiting for a TX byte : CS# active", C_TB_SCOPE);
    end if;
    for i in depth_tx to C_NB_TX-1 loop
      write_reg(SPI_DATA, pattern(1, i), "Status : TX byte " & to_string(i), clk, sbi_if);
    end loop;
    poll_status(x"40", x"40", "Status busy during the transaction", clk, sbi_if);
    poll_status(x"40", x"00", "Status not busy at the end of the transaction", clk, sbi_if);
    check_value(pads.cs_b, '1', ERROR, "Status not busy : CS# released", C_TB_SCOPE);
    wait_end_of_transaction(v_nb_trans, "Status TX", tb_rsp, pads);
    check_value(tb_rsp.slave_nb_bytes, C_NB_TX, ERROR, "Status TX : " & to_string(C_NB_TX) & " bytes in the transaction", C_TB_SCOPE);
    check_mosi(C_NB_TX, 1, 0, "Status TX", tb_rsp);
    check_reg(SPI_STATUS, x"15", "Status idle after the TX transaction", clk, sbi_if);

    -- RX FIFO full (depth_rx bytes) + 1 byte held by spi_master : the master
    -- waits (busy) with the next byte until the RX FIFO is read. Commands of
    -- 4 bytes, the last one with last
    slave_setup(1, true, 2, tb_req);
    v_nb := C_NB_RX;
    while v_nb > 4 loop
      write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, false, true, false, 4), "Status : command RX 4 bytes, not last", clk, sbi_if);
      v_nb := v_nb - 4;
    end loop;
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, false, true, true , v_nb), "Status : command RX " & to_string(v_nb) & " bytes, last", clk, sbi_if);
    poll_status(x"0C", x"08", "Status RX FIFO full", clk, sbi_if);
    -- Several byte times (16*(ratio+1) cycles each) : the last byte is
    -- received, the master must hold it (no overwrite) and keep CS# active
    cycles(100*(C_RATIO+1), clk);
    check_reg(SPI_STATUS, x"59", "Status RX FIFO full, master waiting (tx_empty, rx_full, cmd_empty, busy)", clk, sbi_if);
    check_value(pads.cs_b, '0', ERROR, "Status RX FIFO full : CS# still active", C_TB_SCOPE);
    for i in 0 to C_NB_RX-1 loop
      poll_status(x"04", x"00", "Status RX byte " & to_string(i) & " available", clk, sbi_if);
      check_reg(SPI_DATA, pattern(2+100, i), "Status : RX byte " & to_string(i), clk, sbi_if);
    end loop;
    poll_status(x"40", x"00", "Status not busy at the end of the RX transaction", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "Status RX", tb_rsp, pads);
    check_value(tb_rsp.slave_nb_bytes, C_NB_RX, ERROR, "Status RX : " & to_string(C_NB_RX) & " bytes in the transaction", C_TB_SCOPE);
    check_reg(SPI_STATUS, x"15", "Status idle after the RX transaction", clk, sbi_if);
  end procedure;

end package body tb_SPI_cmd_pkg;
