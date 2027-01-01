-------------------------------------------------------------------------------
-- Title      : tb_SPI_it_pkg
-- Project    : SPI
-------------------------------------------------------------------------------
-- File       : tb_SPI_it_pkg.vhd
-- Author     : mrosiere
-------------------------------------------------------------------------------
-- Description: Scenarios it_fifo, it_done and it_mask of tb_SPI (isr, imr and
--              it_o), each one from reset :
--              * it_fifo : levels [3:0], TX FIFO empty / full, RX FIFO not
--                          empty / full
--              * it_done : event [4], end of the transaction
--              * it_mask : imr masks it_o but not isr, a write to isr only
--                          clears the bits written at 1
-------------------------------------------------------------------------------
-- Copyright (c) 2027
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2027-01-01  1.0      mrosiere Created (issue #25)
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

package tb_SPI_it_pkg is

  -- isr follows the level of the FIFOs : TX FIFO empty, neither, full, RX FIFO
  -- not empty, full. it_o rises when the last byte leaves the TX FIFO, and
  -- when a byte is received. A level cannot be cleared while it is active
  procedure test_it_fifo
    (constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    );

  -- End of the transaction : no event between two commands (CS# low) nor
  -- between two transactions queued back to back, one event when CS# is high
  -- and no command is pending, one event at an abort with a command in the
  -- FIFO. Cleared for good
  procedure test_it_done
    (signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    );

  -- The five sources are recorded in isr while imr = 0, it_o stays at 0. Then
  -- each bit of imr enables its own source, each bit of isr is cleared alone
  procedure test_it_mask
    (constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    );

end package tb_SPI_it_pkg;

package body tb_SPI_it_pkg is

  constant C_RATIO    : natural := 1;
  constant C_BYTE     : natural := 16*(C_RATIO+1);  -- Byte time, in clk cycles

  constant C_TX_EMPTY : std_logic_vector(7 downto 0) := x"01";
  constant C_TX_FULL  : std_logic_vector(7 downto 0) := x"02";
  constant C_RX_AVAIL : std_logic_vector(7 downto 0) := x"04";
  constant C_RX_FULL  : std_logic_vector(7 downto 0) := x"08";
  constant C_DONE     : std_logic_vector(7 downto 0) := x"10";
  constant C_ALL      : std_logic_vector(7 downto 0) := x"1F";

  -- value if cond, else no bit
  function when_true
    (constant cond      : in    boolean
    ;constant value     : in    std_logic_vector(7 downto 0)
    ) return std_logic_vector is
  begin
    if cond then return value; end if;
    return x"00";
  end function;

  -- Clear isr, then read it : the levels still active
  procedure check_levels
    (constant value     : in    std_logic_vector(7 downto 0)
    ;constant msg       : in    string
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ) is
  begin
    write_reg(SPI_ISR, C_ALL, "Clear isr", clk, sbi_if);
    check_reg(SPI_ISR, value, "isr after a clear : " & msg, clk, sbi_if);
  end procedure;

  -- it_o, after the cycle of a register write
  procedure check_it
    (constant value     : in    std_logic
    ;constant msg       : in    string
    ;signal   clk       : in    std_logic
    ;signal   pads      : in    pads_t
    ) is
  begin
    cycles(2, clk);
    check_value(pads.it, value, ERROR, "it_o : " & msg, C_TB_SCOPE);
  end procedure;

  procedure wait_it
    (constant msg       : in    string
    ;signal   pads      : in    pads_t
    ) is
  begin
    if pads.it /= '1'
    then
      wait until pads.it = '1' for 1 ms;
    end if;
    check_value(pads.it, '1', ERROR, "it_o : " & msg, C_TB_SCOPE);
  end procedure;

  -- Transaction of nb bytes, 1 to 65 : CONFIG, then KEEP
  procedure start
    (constant tx        : in    boolean
    ;constant rx        : in    boolean
    ;constant nb        : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ) is
  begin
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, tx, rx, nb = 1, 1), "CONFIG command 1 byte", clk, sbi_if);
    if nb > 1
    then
      write_reg(SPI_CMD, SPI_CMD_CFG_KEEP_RAW or SPI_CMD_LAST_ENABLE_RAW or std_logic_vector(to_unsigned(nb-2, 8)), "KEEP command " & to_string(nb-1) & " bytes, last", clk, sbi_if);
    end if;
  end procedure;

  procedure test_it_fifo
    (constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
  begin
    configure('0', '0', C_RATIO, '0', clk, sbi_if, tb_req, pads);
    check_levels(C_TX_EMPTY, "TX FIFO empty", clk, sbi_if);

    -- TX FIFO filled without command
    slave_setup(1, false, 1, tb_req);
    write_reg(SPI_DATA, pattern(1, 0), "TX byte 0", clk, sbi_if);
    check_levels(when_true(depth_tx = 1, C_TX_FULL), "1 byte in the TX FIFO", clk, sbi_if);
    for i in 1 to depth_tx-1 loop
      write_reg(SPI_DATA, pattern(1, i), "TX byte " & to_string(i), clk, sbi_if);
    end loop;
    check_levels(C_TX_FULL, "TX FIFO full", clk, sbi_if);

    -- it_o rises when the last byte leaves the TX FIFO, before its transfer
    write_reg(SPI_IMR, C_TX_EMPTY, "Unmask TX FIFO empty", clk, sbi_if);
    check_it('0', "TX FIFO full", clk, pads);
    start(true, false, depth_tx, clk, sbi_if);
    wait_it("TX FIFO empty", pads);
    check_reg(SPI_STATUS, x"55", "Status : TX FIFO empty, the last byte is not sent yet (busy)", clk, sbi_if);
    write_reg(SPI_ISR, C_TX_EMPTY, "Clear TX FIFO empty while the TX FIFO is empty", clk, sbi_if);
    check_it('1', "TX FIFO still empty", clk, pads);
    write_reg(SPI_IMR, x"00", "Mask TX FIFO empty", clk, sbi_if);
    check_it('0', "TX FIFO empty masked", clk, pads);
    wait_end_of_transaction(v_nb_trans, "TX", tb_rsp, pads);
    check_mosi(depth_tx, 1, 0, "TX", tb_rsp);
    cycles(4, clk);
    check_levels(C_TX_EMPTY, "TX FIFO empty, TX FIFO full cleared", clk, sbi_if);

    -- it_o rises at the first received byte
    slave_setup(1, true, 2, tb_req);
    write_reg(SPI_IMR, C_RX_AVAIL, "Unmask RX FIFO not empty", clk, sbi_if);
    check_it('0', "RX FIFO empty", clk, pads);
    start(false, true, depth_rx, clk, sbi_if);
    wait_it("RX FIFO not empty", pads);
    check_levels(C_TX_EMPTY or C_RX_AVAIL or when_true(depth_rx = 1, C_RX_FULL), "1 byte in the RX FIFO", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "RX", tb_rsp, pads);
    cycles(4, clk);
    check_levels(C_TX_EMPTY or C_RX_AVAIL or C_RX_FULL, "RX FIFO full", clk, sbi_if);
    write_reg(SPI_IMR, C_RX_FULL, "Unmask RX FIFO full", clk, sbi_if);
    check_it('1', "RX FIFO full", clk, pads);
    for i in 0 to depth_rx-1 loop
      check_reg(SPI_DATA, pattern(2+100, i), "RX byte " & to_string(i), clk, sbi_if);
      if i = 0
      then
        check_levels(C_TX_EMPTY or when_true(depth_rx > 1, C_RX_AVAIL), "1 byte read, RX FIFO not full", clk, sbi_if);
        check_it('0', "RX FIFO not full", clk, pads);
      end if;
    end loop;
    check_levels(C_TX_EMPTY, "RX FIFO empty", clk, sbi_if);
  end procedure;

  procedure test_it_done
    (signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
  begin
    configure('0', '0', C_RATIO, '0', clk, sbi_if, tb_req, pads);
    slave_setup(1, false, 1, tb_req);
    write_reg(SPI_IMR, C_DONE, "Unmask end of the transaction", clk, sbi_if);

    -- First command without last : done, but CS# stays low
    write_reg(SPI_CMD , cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, false, 1), "Command TX 1 byte, not last", clk, sbi_if);
    write_reg(SPI_DATA, pattern(1, 0), "TX byte 0", clk, sbi_if);
    cycles(3*C_BYTE, clk);
    check_value(pads.cs_b, '0', ERROR, "Command done, CS# still low", C_TB_SCOPE);
    check_it('0', "between two commands of a transaction", clk, pads);
    start(true, false, 1, clk, sbi_if);
    write_reg(SPI_DATA, pattern(1, 1), "TX byte 1", clk, sbi_if);
    wait_it("end of the transaction", pads);
    check_reg(SPI_STATUS, x"15", "Status : not busy", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "Two commands", tb_rsp, pads);
    check_mosi(2, 1, 0, "Two commands", tb_rsp);
    -- The other sources are cleared : 1 byte fills a TX FIFO of depth 1
    write_reg(SPI_ISR, C_ALL and not C_DONE, "Clear the FIFO sources", clk, sbi_if);
    check_reg(SPI_ISR, C_DONE or C_TX_EMPTY, "isr : end of the transaction", clk, sbi_if);

    -- Event, not a level : it does not come back after the clear
    write_reg(SPI_ISR, C_DONE, "Clear end of the transaction", clk, sbi_if);
    check_it('0', "end of the transaction cleared", clk, pads);
    cycles(10, clk);
    check_reg(SPI_ISR, C_TX_EMPTY, "isr : end of the transaction cleared for good", clk, sbi_if);

    -- Two transactions queued : one event, at the end of the second one
    slave_setup(1, false, 2, tb_req);
    for i in 0 to 1 loop
      write_reg(SPI_DATA, pattern(2, i), "Transaction " & to_string(i) & " : TX byte", clk, sbi_if);
      start(true, false, 1, clk, sbi_if);
    end loop;
    wait_end_of_transaction(v_nb_trans, "First of two transactions", tb_rsp, pads);
    check_it('0', "between two queued transactions", clk, pads);
    wait_it("end of the second transaction", pads);
    wait_end_of_transaction(v_nb_trans, "Second of two transactions", tb_rsp, pads);
    write_reg(SPI_ISR, C_DONE, "Clear end of the transaction", clk, sbi_if);
    check_it('0', "end of the transaction cleared", clk, pads);

    -- Abort while a second command waits in the command FIFO : one event, once
    -- this command is dropped
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, false, 1), "Command TX 1 byte, not last, without its byte", clk, sbi_if);
    write_reg(SPI_CMD, cmd(SPI_CMD_SIZE_SINGLE_RAW, true, false, true , 1), "Command TX 1 byte, last, in the command FIFO", clk, sbi_if);
    cycles(3*C_BYTE, clk);
    check_value(pads.cs_b, '0', ERROR, "Transaction open, waiting for a TX byte", C_TB_SCOPE);
    check_it('0', "transaction open", clk, pads);
    write_reg(SPI_CFG, x"00", "Disable SPI : abort", clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "Abort", tb_rsp, pads);
    cycles(4, clk);
    check_it('1', "abort", clk, pads);
    check_reg(SPI_STATUS, x"15", "Status : not busy, command FIFO empty", clk, sbi_if);
  end procedure;

  procedure test_it_mask
    (constant depth_tx  : in    positive
    ;constant depth_rx  : in    positive
    ;signal   clk       : in    std_logic
    ;signal   sbi_if    : inout t_sbi_if
    ;signal   tb_req    : inout tb_req_t
    ;signal   tb_rsp    : in    tb_rsp_t
    ;signal   pads      : in    pads_t
    ) is
    variable v_nb_trans : natural := tb_rsp.slave_nb_trans;
    variable v_imr      : std_logic_vector(7 downto 0);

    -- Unmask one source at a time
    procedure check_sources
      (constant isr     : in    std_logic_vector(7 downto 0)
      ) is
    begin
      check_reg(SPI_ISR, isr, "isr", clk, sbi_if);
      for i in 0 to 4 loop
        v_imr := std_logic_vector(to_unsigned(2**i, 8));
        write_reg(SPI_IMR, v_imr, "Unmask source " & to_string(i), clk, sbi_if);
        check_it(isr(i), "source " & to_string(i) & " alone, isr = 0x" & to_hstring(isr), clk, pads);
      end loop;
      write_reg(SPI_IMR, x"00", "Mask every source", clk, sbi_if);
      check_it('0', "every source masked", clk, pads);
    end procedure;

  begin
    configure('0', '0', C_RATIO, '0', clk, sbi_if, tb_req, pads);

    -- The five sources, one after the other, masked
    slave_setup(1, false, 1, tb_req);
    for i in 0 to depth_tx-1 loop
      write_reg(SPI_DATA, pattern(1, i), "TX byte " & to_string(i), clk, sbi_if);
    end loop;
    start(true, false, depth_tx, clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "TX", tb_rsp, pads);
    slave_setup(1, true, 2, tb_req);
    start(false, true, depth_rx, clk, sbi_if);
    wait_end_of_transaction(v_nb_trans, "RX", tb_rsp, pads);
    for i in 0 to depth_rx-1 loop
      check_reg(SPI_DATA, pattern(2+100, i), "RX byte " & to_string(i), clk, sbi_if);
    end loop;
    check_it('0', "every source masked", clk, pads);

    -- Only TX FIFO empty is still active : the others are events of the past
    check_sources(C_ALL);
    write_reg(SPI_ISR, C_TX_FULL or C_RX_FULL, "Clear TX FIFO full and RX FIFO full", clk, sbi_if);
    check_sources(C_TX_EMPTY or C_RX_AVAIL or C_DONE);
    write_reg(SPI_ISR, C_RX_AVAIL or C_DONE, "Clear RX FIFO not empty and end of the transaction", clk, sbi_if);
    check_sources(C_TX_EMPTY);

    -- 5 bits in imr
    write_reg(SPI_IMR, x"FF", "Unmask every source", clk, sbi_if);
    check_reg(SPI_IMR, C_ALL, "Read back imr", clk, sbi_if);
    check_it('1', "every source unmasked", clk, pads);
  end procedure;

end package body tb_SPI_it_pkg;
