-------------------------------------------------------------------------------
-- Title      : sbi_GPIO
-- Project    : PicoSOC
-------------------------------------------------------------------------------
-- File       : sbi_GPIO.vhd
-- Author     : Mathieu Rosiere
-- Company    : 
-- Created    : 2017-03-30
-- Last update: 2027-01-01
-- Platform   : 
-- Standard   : VHDL'87
-------------------------------------------------------------------------------
-- Description:
-------------------------------------------------------------------------------
-- Copyright (c) 2017
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author  Description
-- 2025-06-13  0.1      mrosiere Created
-- 2025-11-22  1.0      mrosiere Use sbi instead pbi
-- 2026-12-07  1.1      mrosiere DEPTH_CMD / DEPTH_TX / DEPTH_RX : positive,
--                               default 1 (no more depth 0)
-- 2027-01-01  2.0      mrosiere Interruption : isr, imr and it_o (GIC_core) ;
--                               4 chip selects : cs_b_o and cs_b_oe_o on 4
--                               bits, field cs of cfg
-------------------------------------------------------------------------------

library IEEE;
use     IEEE.STD_LOGIC_1164.ALL;
use     IEEE.numeric_std.ALL;
use     ieee.std_logic_textio.all;
use     std.textio.all;

library asylum;
use     asylum.sbi_pkg.all;
use     asylum.spi_pkg.all;
use     asylum.SPI_csr_pkg.all;
use     asylum.GIC_pkg.all;

entity sbi_SPI is
  generic(
    NAME                  : string  := "";
    USER_DEFINE_PRESCALER : boolean;                        -- Parameters to use the enable the User define Prescaler
    PRESCALER_RATIO       : std_logic_vector(8-1 downto 0); -- Default value for prescaler ratio
    DEPTH_CMD             : positive := 1;  -- Command FIFO depth (minimum 1)
    DEPTH_TX              : positive := 1;  -- TX FIFO depth (minimum 1)
    DEPTH_RX              : positive := 1;  -- RX FIFO depth (minimum 1)
    RX_LATE_SAMPLE        : boolean := false;   -- true : io_i registered and sampled half a SCLK period later
    HANDLE_HOLD_WP        : boolean := false;
    CS_HIGH_MIN_CYCLES    : natural := 0;   -- Min clk_i cycles with CS# high between 2 transactions (tSHSL)

    FILENAME_CMD          : string  := "dump_spi_cmd.txt";
    FILENAME_TX           : string  := "dump_spi_tx.txt";
    FILENAME_RX           : string  := "dump_spi_rx.txt"

    );
  port   (
    clk_i            : in  std_logic;
    arst_b_i         : in  std_logic; -- asynchronous reset

    -- Bus
    sbi_ini_i        : in  sbi_ini_t;
    sbi_tgt_o        : out sbi_tgt_t;
    
    -- SPI Interface
    sclk_o           : out std_logic;
    sclk_oe_o        : out std_logic;
    cs_b_o           : out std_logic_vector(4-1 downto 0); -- One CS# per slave, selected by cfg.cs
    cs_b_oe_o        : out std_logic_vector(4-1 downto 0);
    --                     Input/Ouput
    --                     0 - MOSI
    --                     1 - MISO
    --                     2 - Write Protect (active low)
    --                     3 - Hold (active low)
    io_o             : out std_logic_vector(8-1 downto 0);
    io_i             : in  std_logic_vector(8-1 downto 0);
    io_oe_o          : out std_logic_vector(8-1 downto 0);

    -- Interruption
    it_o             : out std_logic
    );

end entity sbi_SPI;

architecture rtl of sbi_SPI is

-- synthesis translate_off
  file     file_cmd               : text open write_mode is FILENAME_CMD;
  file     file_tx                : text open write_mode is FILENAME_TX;
  file     file_rx                : text open write_mode is FILENAME_RX;
-- synthesis translate_on

  signal   sw2hw                  : SPI_sw2hw_t;
  signal   hw2sw                  : SPI_hw2sw_t;
           
  alias    tx_tvalid              : std_logic        is sw2hw.data.valid;
  alias    tx_tready              : std_logic        is hw2sw.data.ready;
  alias    tx_tdata               : std_logic_vector is sw2hw.data.value;
                                                     
  alias    rx_tvalid              : std_logic        is hw2sw.data.valid;
  alias    rx_tready              : std_logic        is sw2hw.data.ready;
  alias    rx_tdata               : std_logic_vector is hw2sw.data.value;

  alias    cmd_tvalid             : std_logic        is sw2hw.cmd.valid;
  alias    cmd_tready             : std_logic        is hw2sw.cmd.ready;
  alias    cmd_cfg                : std_logic        is sw2hw.cmd.cfg(0)      ;
  alias    cmd_last               : std_logic        is sw2hw.cmd.last(0)     ;
  signal   cmd_enable_rx          : std_logic        ;
  signal   cmd_enable_tx          : std_logic        ;
  signal   cmd_size               : std_logic_vector(2-1 downto 0);
  signal   cmd_nb_bytes           : std_logic_vector(6-1 downto 0);
  signal   dump_init              : std_logic := '0';
  signal   spi_cs_b               : std_logic;
  signal   spi_cs_b_oe            : std_logic;
  signal   spi_busy               : std_logic;
  signal   busy                   : std_logic;
  signal   busy_r                 : std_logic;
  signal   it                     : std_logic_vector(5-1 downto 0); -- Interrupt sources, same bits as isr

  -- Save command
  alias    spi_master_arst_b      : std_logic        is sw2hw.cfg.spi_enable(0);
  signal   cmd_enable_rx_r        : std_logic;
  signal   cmd_enable_tx_r        : std_logic;
  signal   cmd_size_r             : std_logic_vector(2-1 downto 0);

  signal   spi_tx_tready          : std_logic;
  signal   spi_cmd_tready         : std_logic;
  
begin  -- architecture rtl

  -- spi_enable = 0 : the pending commands and TX bytes are dropped
  -- (FIFO flush, and no blocking write while the SPI master is disabled)
  hw2sw.data.ready <= spi_tx_tready  or not spi_master_arst_b;
  hw2sw.cmd.ready  <= spi_cmd_tready or not spi_master_arst_b;

  process(clk_i,spi_master_arst_b)
  begin
    if spi_master_arst_b = '0'
    then
      cmd_enable_tx_r <= '0';
      cmd_enable_rx_r <= '0';
      cmd_size_r      <= "00";
    elsif rising_edge(clk_i)
    then
      if (cmd_tvalid = '1' and
          cmd_tready = '1' and
          cmd_cfg    = '0')
      then
        cmd_enable_tx_r <= sw2hw.cmd.enable_tx(0);
        cmd_enable_rx_r <= sw2hw.cmd.enable_rx(0);
        cmd_size_r      <= sw2hw.cmd.size        ;
      end if;
    end if;
  end process;

  cmd_enable_tx  <=      sw2hw.cmd.enable_tx(0) when cmd_cfg ='0' else  cmd_enable_tx_r;
  cmd_enable_rx  <=      sw2hw.cmd.enable_rx(0) when cmd_cfg ='0' else  cmd_enable_rx_r;
  cmd_size       <=      sw2hw.cmd.size         when cmd_cfg ='0' else  cmd_size_r     ;
  cmd_nb_bytes   <= X"0"&sw2hw.cmd.nb_bytes     when cmd_cfg ='0' else  sw2hw.cmd.enable_tx(0) &
                                                                        sw2hw.cmd.enable_rx(0) &
                                                                        sw2hw.cmd.size         &
                                                                        sw2hw.cmd.nb_bytes     ;

  ins_csr : SPI_registers
  generic map
  ( MODULE_NAME           => NAME
   ,USER_DEFINE_PRESCALER => USER_DEFINE_PRESCALER
   ,PRESCALER_RATIO       => PRESCALER_RATIO
   ,DEPTH_CMD             => DEPTH_CMD
   ,DEPTH_TX              => DEPTH_TX
   ,DEPTH_RX              => DEPTH_RX
    )
  port map
  (
    clk_i     => clk_i    
   ,arst_b_i  => arst_b_i 
   ,sbi_ini_i => sbi_ini_i
   ,sbi_tgt_o => sbi_tgt_o
   ,sw2hw_o   => sw2hw    
   ,hw2sw_i   => hw2sw   
  );

  ins_spi_master : spi_master
    generic map(
      PRESCALER_WIDTH      => 8
     ,RX_LATE_SAMPLE       => RX_LATE_SAMPLE
     ,HANDLE_HOLD_WP       => HANDLE_HOLD_WP
     ,CS_HIGH_MIN_CYCLES   => CS_HIGH_MIN_CYCLES
     )
    port map
    ( clk_i                 => clk_i
     ,arst_b_i              => sw2hw.cfg.spi_enable(0)
     ,tx_tvalid_i           => sw2hw.data.valid
     ,tx_tready_o           => spi_tx_tready
     ,tx_tdata_i            => sw2hw.data.value
     ,rx_tvalid_o           => hw2sw.data.valid
     ,rx_tready_i           => sw2hw.data.ready
     ,rx_tdata_o            => hw2sw.data.value
     ,cmd_tvalid_i          => sw2hw.cmd.valid
     ,cmd_tready_o          => spi_cmd_tready
     ,cmd_tlast_i           => sw2hw.cmd.last(0)
     ,cmd_keep_i            => cmd_cfg
     ,cmd_enable_rx_i       =>       cmd_enable_rx
     ,cmd_enable_tx_i       =>       cmd_enable_tx
     ,cmd_nb_bytes_i        =>       cmd_nb_bytes
     ,cmd_size_i            =>       cmd_size
     ,cfg_cpol_i            => sw2hw.cfg.cpol(0)
     ,cfg_cpha_i            => sw2hw.cfg.cpha(0)
     ,cfg_prescaler_ratio_i => sw2hw.prescaler.ratio
     ,cfg_loopback_i        => sw2hw.cfg.loopback(0)
     ,sclk_o                => sclk_o   
     ,sclk_oe_o             => sclk_oe_o
     ,cs_b_o                => spi_cs_b
     ,cs_b_oe_o             => spi_cs_b_oe
     ,io_i                  => io_i
     ,io_o                  => io_o
     ,io_oe_o               => io_oe_o
     ,busy_o                => spi_busy
    );

  -- Chip selects : the one selected by cfg.cs follows spi_master, the others
  -- stay high. cfg.cs changes while CS# is high (status.busy = 0) : no glitch.
  gen_cs_b : for i in cs_b_o'range generate
    cs_b_o(i) <= spi_cs_b when unsigned(sw2hw.cfg.cs) = i else '1';
  end generate gen_cs_b;

  cs_b_oe_o                 <= (others => spi_cs_b_oe);

  -- Status register (read only)
  hw2sw.status.we           <= '0';
  hw2sw.status.tx_empty (0) <= sw2hw.data.sw2hw_empty;
  hw2sw.status.tx_full  (0) <= sw2hw.data.sw2hw_full;
  hw2sw.status.rx_empty (0) <= sw2hw.data.hw2sw_empty;
  hw2sw.status.rx_full  (0) <= sw2hw.data.hw2sw_full;
  hw2sw.status.cmd_empty(0) <= sw2hw.cmd.sw2hw_empty;
  hw2sw.status.cmd_full (0) <= sw2hw.cmd.sw2hw_full;
  hw2sw.status.busy     (0) <= busy;

  busy                      <= spi_busy or sw2hw.cmd.valid; -- transaction in progress or command pending

  -----------------------------------------------------------------------------
  -- Interruptions
  -----------------------------------------------------------------------------
  -- Sources : levels [0] TX FIFO empty, [1] TX FIFO full,
  --                  [2] RX FIFO not empty, [3] RX FIFO full,
  --           event  [4] end of the transaction (busy goes from 1 to 0)
  -- The isr bit of an active source is set every cycle, and stays set until
  -- software writes 1 to it. A source active in the cycle of the clear wins
  -- (priority "hw").
  process(clk_i,arst_b_i)
  begin
    if arst_b_i = '0'
    then
      busy_r <= '0';
    elsif rising_edge(clk_i)
    then
      busy_r <= busy;
    end if;
  end process;

  it <= (busy_r and not busy)        &
        (    sw2hw.data.hw2sw_full ) &
        (not sw2hw.data.hw2sw_empty) &
        (    sw2hw.data.sw2hw_full ) &
        (    sw2hw.data.sw2hw_empty);

  hw2sw.isr.we <= '1';

  ins_GIC_core : GIC_core
    port map(
      itm_o     => it_o
     ,its_i     => it
     ,isr_i     => sw2hw.isr.value
     ,isr_set_o => hw2sw.isr.value
     ,imr_i     => sw2hw.imr.enable
     );

-- synthesis translate_off
  process (clk_i) is
    variable line_buffer : line;

  begin  -- process

    if rising_edge(clk_i)
    then
      if dump_init = '0'
      then
        dump_init <= '1';

        write(line_buffer, string'("TX format: <binary> - 0x<hex> - <char>"));
        writeline(file_tx, line_buffer);

        write(line_buffer, string'("RX format: <binary> - 0x<hex> - <char>"));
        writeline(file_rx, line_buffer);

        write(line_buffer, string'("CMD format: cfg - enable_tx - enable_rx - last - 0x<nb_bytes> - Size 0x<size>"));
        writeline(file_cmd, line_buffer);
      end if;

      if (tx_tvalid and tx_tready)
      then
        write    (line_buffer, tx_tdata);
        write    (line_buffer, string'(" - 0x"));
        write    (line_buffer, to_hstring(tx_tdata));
        write    (line_buffer, string'(" - "));
        write    (line_buffer, character'val(to_integer(unsigned(tx_tdata))));
        writeline(file_tx, line_buffer);
      end if;

      if (rx_tvalid and rx_tready)
      then
        write    (line_buffer, rx_tdata);
        write    (line_buffer, string'(" - 0x"));
        write    (line_buffer, to_hstring(rx_tdata));
        write    (line_buffer, string'(" - "));
        write    (line_buffer, character'val(to_integer(unsigned(rx_tdata))));
        writeline(file_rx, line_buffer);
      end if;

      if (cmd_tvalid and cmd_tready)
      then
        write    (line_buffer, cmd_cfg);
        write    (line_buffer, string'(" - "));
        write    (line_buffer, cmd_enable_tx);
        write    (line_buffer, string'(" - "));
        write    (line_buffer, cmd_enable_rx);
        write    (line_buffer, string'(" - "));
        write    (line_buffer, cmd_last);
        write    (line_buffer, string'(" - 0x"));
        write    (line_buffer, to_hstring(cmd_nb_bytes));
        write    (line_buffer, string'(" - Size 0x"));
        write    (line_buffer, to_hstring(cmd_size));
        writeline(file_cmd, line_buffer);
      end if;

    end if;
  end process;
-- synthesis translate_on
end architecture rtl;
