-------------------------------------------------------------------------------
-- Title      : SPI_master
-- Project    : PicoSOC
-------------------------------------------------------------------------------
-- File       : SPI_master.vhd
-- Author     : Mathieu Rosiere
-- Company    : 
-- Created    : 2025-05-17
-- Last update: 2027-01-01
-- Platform   : 
-- Standard   : VHDL'93/02
-------------------------------------------------------------------------------
-- Description:
-- It's a SPI_master component
-------------------------------------------------------------------------------
-- Copyright (c) 2025
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2025-05-17  0.1      mrosiere Created
-- 2027-01-01  0.2      mrosiere Burst : SCLK does not stop between 2 bytes
--                               when the next one is ready (issue #23)
-------------------------------------------------------------------------------

library IEEE;
use     IEEE.STD_LOGIC_1164.ALL;
use     IEEE.numeric_std.ALL;
library asylum;
use     asylum.math_pkg.all;
use     asylum.spi_pkg.all;
use     asylum.spi_csr_pkg.all;
 
entity spi_master is
  generic (
    RX_LATE_SAMPLE       : boolean := false; -- true : io_i registered and sampled half a SCLK period later (MISO round trip of one SCLK period)
    PRESCALER_WIDTH      : integer := 8;
    HANDLE_HOLD_WP       : boolean := false;
    CS_HIGH_MIN_CYCLES   : natural := 0      -- Min clk_i cycles with CS# high between 2 transactions (tSHSL)
    );
  port (
    -- Clock & Reset
    clk_i                : in  std_logic;
    arst_b_i             : in  std_logic;

    -- Data From AXI Stream To SPI
    tx_tvalid_i          : in  std_logic;
    tx_tready_o          : out std_logic;
    tx_tdata_i           : in  std_logic_vector(8-1 downto 0);

    -- Data From SPI To AXI Stream
    rx_tvalid_o          : out std_logic;
    rx_tready_i          : in  std_logic;
    rx_tdata_o           : out std_logic_vector(8-1 downto 0);
    
    -- Command
    cmd_tvalid_i         : in  std_logic;
    cmd_tready_o         : out std_logic;
    cmd_tlast_i          : in  std_logic;
    cmd_keep_i           : in  std_logic := '0'; -- 1 : enable_rx/tx are kept from the previous command (no STOP decode)
    cmd_enable_rx_i      : in  std_logic;
    cmd_enable_tx_i      : in  std_logic;
    cmd_nb_bytes_i       : in  std_logic_vector;
    cmd_size_i           : in  std_logic_vector; -- 0 : Single / 1 : dual / 2 : quad / 3 : octo

    -- Configuration
    cfg_cpol_i           : in  std_logic;
    cfg_cpha_i           : in  std_logic;
    cfg_prescaler_ratio_i: in  std_logic_vector(PRESCALER_WIDTH-1 downto 0);
    cfg_loopback_i       : in  std_logic;
    
    -- SPI Interface
    sclk_o               : out std_logic;
    sclk_oe_o            : out std_logic;
    cs_b_o               : out std_logic;
    cs_b_oe_o            : out std_logic;

    --                     Input/Ouput
    --                     0 - MOSI
    --                     1 - MISO
    --                     2 - Write Protect (active low)
    --                     3 - Hold (active low)
    io_o                 : out std_logic_vector(8-1 downto 0);
    io_i                 : in  std_logic_vector(8-1 downto 0);
    io_oe_o              : out std_logic_vector(8-1 downto 0);

    -- Status
    busy_o               : out std_logic  -- 1 : transaction in progress (FSM not idle or CS# active)
    );
end entity spi_master;
 
architecture rtl of spi_master is
 
    type   state_t is (IDLE, START, TRANSFER, POSTAMBLE, DONE);
    signal state_r            : state_t;

    signal state_is_IDLE      : std_logic;
    signal state_is_START     : std_logic;
    signal state_is_TRANSFER  : std_logic;
    signal state_is_POSTAMBLE : std_logic;
    signal state_is_DONE      : std_logic;

    signal miso               : std_logic;

    signal rx_io_r            : std_logic_vector(8-1 downto 0);
    signal rx_miso_r          : std_logic;
    signal rx_late_r          : std_logic;
    signal rx_capture_r       : std_logic;

    -- Shift the received bits in the RX register (MSB first)
    function rx_shift (data : std_logic_vector(8-1 downto 0);
                       size : std_logic_vector;
                       miso : std_logic;
                       io   : std_logic_vector(8-1 downto 0)) return std_logic_vector is
    begin
      if    size = SPI_CMD_SIZE_SINGLE then return data(6 downto 0) & miso;
      elsif size = SPI_CMD_SIZE_DUAL   then return data(5 downto 0) & io(1 downto 0);
      elsif size = SPI_CMD_SIZE_QUAD   then return data(3 downto 0) & io(3 downto 0);
      else                                  return io(7 downto 0);
      end if;
    end function rx_shift;
    
    signal sclk_r             : std_logic;
    signal sclk_oe_r          : std_logic;
    signal io_o_r             : std_logic_vector(8-1 downto 0);
    signal io_oe_r            : std_logic_vector(8-1 downto 0);
    signal cs_b_r             : std_logic;
    signal cs_b_oe_r          : std_logic;
    signal prescaler_cnt_r    : unsigned (PRESCALER_WIDTH-1 downto 0);
    signal prescaler_is_min   : std_logic;
    signal bit_sample         : std_logic;
    signal bit_shift          : std_logic;
    signal cnt_bit_r          : unsigned (3 downto 0);
    signal cnt_bit_r_next     : unsigned (3 downto 0);
    signal cnt_byte_r         : unsigned (cmd_nb_bytes_i'range); -- Bytes of the command after this one
    
    signal data_tx_r          : std_logic_vector(8-1 downto 0);
    signal data_rx_r          : std_logic_vector(8-1 downto 0);
    signal tx_tready_r        : std_logic;
    signal rx_tdata_r         : std_logic_vector(8-1 downto 0);
    signal rx_tvalid_r        : std_logic;
    signal cmd_tready_r       : std_logic;
    signal cmd_tlast_r        : std_logic;
    signal cmd_enable_rx_r    : std_logic;
    signal cmd_enable_tx_r    : std_logic;
    signal cmd_size_r         : std_logic_vector(cmd_size_i'range);
    signal cnt_bit_off        : unsigned (3 downto 0);

    -- Burst : the next byte follows without stopping SCLK
    signal bit_last_r         : std_logic; -- Last bits of the byte to sample
    signal byte_end           : std_logic; -- Last edge of the byte in TRANSFER
    signal byte_last          : std_logic; -- Last byte of the command
    signal next_cmd_ok        : std_logic; -- Another byte in the command, or a KEEP command follows
    signal next_tx_ok         : std_logic; -- Byte to send ready    (if needed)
    signal next_rx_ok         : std_logic; -- Received byte can go  (if needed)
    signal burst_ok           : std_logic; -- Next byte can start on the last edge of this one
    signal data_tx            : std_logic_vector(8-1 downto 0);
    signal data_rx_next       : std_logic_vector(8-1 downto 0);
    signal rx_push_r          : std_logic; -- Burst : the received byte has still to go in rx_tdata_r

    signal cycle_phase_r      : std_logic;
    signal cycle_posedge_r    : std_logic;
    signal cycle_negedge_r    : std_logic;

    signal cs_high_cnt_r      : natural range 0 to CS_HIGH_MIN_CYCLES;
begin

  -----------------------------------------------------------------------------
  -- Prescaler
  -----------------------------------------------------------------------------
  --                     
  -- Prescaler counter   X 3 X 2 X 1 X 0 X 3 X 2 X 1 X 0 X 3 X 2
  --                                  ___             ___
  -- Prescaler min      _____________/   \___________/   \______
  --                                      ________________
  -- cycle_phase_r          _____________/                \_____
  --                                     ___                
  -- cycle_posedge_r       _____________/   \______________________
  --                                                     ___
  -- cycle_negedge_r       _____________________________/   \______
                                          
  -- In this architecture, SAMPLE & SHIFT phase is fix.
  -- SCLK Depend of this signals

  -- The prescaler is "free-running".
  -- TODO : reduce the power cumsoption if active only during transfert
  process(clk_i,arst_b_i)
  begin
    if arst_b_i = '0'
    then
      prescaler_cnt_r  <= (others => '0');

      cycle_phase_r    <= '0';
      cycle_posedge_r  <= '0';
      cycle_negedge_r  <= '0';
      
    elsif rising_edge(clk_i)
    then
      cycle_posedge_r  <= '0';
      cycle_negedge_r  <= '0';

      if prescaler_is_min = '1'
      then
        prescaler_cnt_r <= unsigned(cfg_prescaler_ratio_i);
        cycle_phase_r   <= not cycle_phase_r;
        cycle_posedge_r <= '1' when cycle_phase_r='0' else
                           '0';
        cycle_negedge_r <= '1' when cycle_phase_r='1' else
                           '0';
      else
        prescaler_cnt_r <= prescaler_cnt_r - 1;
      end if;
    end if;
  end process;

  prescaler_is_min <= '1' when unsigned(prescaler_cnt_r) = 0 else
                      '0';
                                          
  bit_sample       <= cycle_posedge_r;
  bit_shift        <= cycle_negedge_r;

  -----------------------------------------------------------------------------
  -- Burst
  -----------------------------------------------------------------------------
  -- At the last edge of a byte, the next byte starts at once if everything is
  -- ready: SCLK does not stop. Else the FSM goes through POSTAMBLE.
  -- Example: CPHA = 0, single
  --                       _____       _____       _____       _____
  -- SCLK           \_____/     \_____/     \_____/     \_____/     \
  -- MOSI           X   bit 1   X   bit 0   X   bit 7   X   bit 6   X
  -- byte_end                               ^ bit 7 of the next byte is driven

  byte_end         <= (not cfg_cpha_i and bit_shift  and cnt_bit_r(3)) or -- 8 bits sampled
                      (    cfg_cpha_i and bit_sample and bit_last_r  );

  byte_last        <= '1' when cnt_byte_r = 0 else
                      '0';

  -- Only a KEEP command can follow: same lanes and same directions
  next_cmd_ok      <= not byte_last or (not cmd_tlast_r and cmd_tvalid_i and cmd_keep_i);
  next_tx_ok       <= not cmd_enable_tx_r or tx_tvalid_i;
  -- rx_tdata_r must be free for this byte before the next one fills data_rx_r
  next_rx_ok       <= not cmd_enable_rx_r or (not rx_push_r and (not rx_tvalid_r or rx_tready_i));

  burst_ok         <= next_cmd_ok and next_tx_ok and next_rx_ok;

  -- Bits driven on the shift edge : if CPHA = 0, the last shift edge of a byte
  -- drives the first bits of the next one (not used if SCLK stops)
  data_tx          <= tx_tdata_i when cnt_bit_r(3) = '1' else
                      data_tx_r;

  -- RX register with the sampled bits
  data_rx_next     <= rx_shift(data_rx_r, cmd_size_r, rx_miso_r, rx_io_r) when RX_LATE_SAMPLE = true else
                      rx_shift(data_rx_r, cmd_size_r, miso     , io_i   );

  -----------------------------------------------------------------------------
  -- FSM
  -----------------------------------------------------------------------------
  process(clk_i,arst_b_i)
  begin
    if arst_b_i = '0'
    then
      state_r     <= IDLE;
      cs_b_r      <= '1'; -- CS Inactive
      cs_b_oe_r   <= '1'; -- Active pad : CS# is driven inactive (high)
      sclk_r      <= '0';
      sclk_oe_r   <= '1'; -- Active pad : SCLK is driven to CPOL
      io_o_r      <= (others => '0');
      io_oe_r     <= (others => '0');
      tx_tready_r <= '0'; -- Never Ready during reset
      rx_tvalid_r <= '0'; -- Never Valid during reset (compliance with AXI-STREAM Protocol Specification)
      cmd_tready_r<= '0'; -- Never Ready during reset
      cnt_bit_r   <= (others => '0');
      cnt_byte_r  <= (others => '0');
      data_tx_r   <= (others => '0');
      rx_late_r   <= '0';
      rx_capture_r<= '0';
      rx_push_r   <= '0';
      bit_last_r  <= '0';
      data_rx_r   <= (others => '0');
      rx_tdata_r  <= (others => '0');
      cs_high_cnt_r <= CS_HIGH_MIN_CYCLES;
      
      if HANDLE_HOLD_WP = true 
      then
        io_oe_r(SPI_IO_HOLD_B) <= '1';
        io_oe_r(SPI_IO_WP_B  ) <= '1';
        io_o_r (SPI_IO_HOLD_B) <= '1'; -- HOLD# inactive
        io_o_r (SPI_IO_WP_B  ) <= '1'; -- WP#   inactive
      end if;

    elsif rising_edge(clk_i)
    then
      cs_b_oe_r   <= '1'; -- Active pad
      sclk_oe_r   <= '1'; -- Active pad
      cmd_tready_r<= '0'; -- tready is always reset because tready is set to 1 when tvalid is 1
      tx_tready_r <= '0'; -- tready is always reset because tready is set to 1 when tvalid is 1

      -- Registered for the timing : used if CPHA = 1, where cnt_bit_r is stable
      -- for 2 clk_i cycles at least before each sample edge
      bit_last_r  <= '1' when cnt_bit_r_next = 8 else
                     '0';

      -- CS# high guard (tSHSL) : count the clk_i cycles with CS# high
      if (cs_b_r = '1' and cs_high_cnt_r /= 0)
      then
        cs_high_cnt_r <= cs_high_cnt_r - 1;
      end if;

      -- RX FIFO Managment
      if (rx_tvalid_r = '1' and rx_tready_i = '1')
      then
        rx_tvalid_r <= '0';
      end if;
                                          
      case state_r is
        -----------------------------------------------------------------------
        -- IDLE State
        -- In IDLE State, no SPI transmision (CS_B = 1)
        -- Wait New Command from AXIS
        -----------------------------------------------------------------------
        when IDLE =>
                                         
          -- Wait to Receive new command
          if cmd_tvalid_i = '1'
          then
            -- Ack the axistream transfert
            cmd_tready_r        <= '1';
            -- Save the Command
            cmd_tlast_r         <= cmd_tlast_i        ;
            cmd_enable_rx_r     <= cmd_enable_rx_i    ;
            cmd_enable_tx_r     <= cmd_enable_tx_i    ;
            cnt_byte_r          <= unsigned(cmd_nb_bytes_i);
            cmd_size_r          <= cmd_size_i;

            if (cmd_tlast_i     = '1' and
                cmd_keep_i      = '0' and
                cmd_enable_rx_i = '0' and
                cmd_enable_tx_i = '0')
            then
              -- STOP SPI Transaction
              state_r            <= DONE;
            else
              -- START SPI Transaction
              state_r            <= START;
            end if;
          end if;
          
        -----------------------------------------------------------------------
        -- START State
        -- The set the CS_B
        -- Depending the Command, Active the MOSI and the Wait the TX FIFO
        -----------------------------------------------------------------------
        when START =>
          -- A new transaction (CS# high) waits the end of the CS# high guard
          if (bit_sample = '1' and (cs_b_r = '0' or cs_high_cnt_r = 0))
          then
            -- CS_B is active
            cs_b_r    <= '0';
            -- Reset the counter bit
            cnt_bit_r <= (others => '0');

            -- Need TX ? Active MOSI oe pad
            io_o_r      <= (others => '0');
            io_oe_r     <= (others => '0');

            if cmd_enable_tx_r = '1'
            then
              -- Need TX.
              -- For single SPI the scalar MOSI output is kept for compatibility,
              -- while the multi-lane IO bus is used for dual/quad/octo modes.
              io_oe_r <= (others => '0');
    
              if cmd_enable_tx_r = '1' then
                case cmd_size_r is
                  when SPI_CMD_SIZE_DUAL  =>
                    io_oe_r(1 downto 0) <= (others => '1');
                  when SPI_CMD_SIZE_QUAD  =>
                    io_oe_r(3 downto 0) <= (others => '1');
                  when SPI_CMD_SIZE_OCTAL =>
                    io_oe_r(7 downto 0) <= (others => '1');
                  when others    => -- SPI_CMD_SIZE_SINGLE
                    io_oe_r(0)          <= '1';
                end case;
              end if;

              -- Wait TX Data
              if tx_tvalid_i = '1'
              then
                state_r   <= TRANSFER;
                
                -- Ack the axistream transfert
                tx_tready_r <= '1';
                -- Save the data to be shifted out.
                data_tx_r   <= tx_tdata_i;
                data_rx_r   <= (others => '0');
              end if;
            else
              -- Don't Need TX
              --  * Disable PAD
              io_oe_r   <= (others => '0');
              state_r   <= TRANSFER;
            end if;

            -- Manage HOLD/WP pins when requested by generic
            if HANDLE_HOLD_WP = true and cmd_size_r <= SPI_CMD_SIZE_DUAL
            then
              io_oe_r(SPI_IO_HOLD_B) <= '1';
              io_oe_r(SPI_IO_WP_B  ) <= '1';
              io_o_r (SPI_IO_HOLD_B) <= '1';
              io_o_r (SPI_IO_WP_B  ) <= '1';
            end if;

          end if;

        -----------------------------------------------------------------------
        -- TRANSFERT State
        -- Send bit per bit the data (MSB First)
        -- Stay in this state while the next byte is ready (burst)
        -----------------------------------------------------------------------
        when TRANSFER =>
          -- Bit Shift Phase
          if (bit_shift = '1')
          then
  
            -- Shift the transmit register after driving the current bit.
            if cmd_enable_tx_r = '1' 
            then
                case cmd_size_r is
                when SPI_CMD_SIZE_DUAL  =>
                  io_o_r (1 downto 0) <= data_tx(7 downto 6);
                  data_tx_r           <= data_tx(5 downto 0) & "00";
                when SPI_CMD_SIZE_QUAD  =>
                  io_o_r (3 downto 0) <= data_tx(7 downto 4);
                  data_tx_r           <= data_tx(3 downto 0) & X"0";
                when SPI_CMD_SIZE_OCTAL =>
                  io_o_r (7 downto 0) <= data_tx;
                  data_tx_r           <= data_tx;
                when others    => -- SPI_CMD_SIZE_SINGLE
                  io_o_r (0)          <= data_tx(7);
                  data_tx_r           <= data_tx(6 downto 0) & '0' ;
               end case;
            end if;
            -- Special case:
            -- If CPHA = 0, the first sample occurs on the first clock edge, so the
            -- clock must still be toggled before the transfer can continue.
            if not (cfg_cpha_i = '0' and cnt_bit_r = 0)
            then
              sclk_r <= not sclk_r;
            end if;

          end if;
          
          -- Bit Sample Phase
          if (bit_sample = '1')
          then
            sclk_r    <= not sclk_r;

            -- Data RX depends of the size
            if RX_LATE_SAMPLE = false
            then
              data_rx_r <= data_rx_next;
            else
              -- Sampled on the next shift edge
              rx_late_r <= '1';
            end if;
            cnt_bit_r <= cnt_bit_r_next;
          end if;

          -- End of the byte
          if (byte_end = '1')
          then
            cnt_bit_r <= (others => '0');

            -- If CPHA = 1, the next byte is driven from the next shift edge
            if cfg_cpha_i = '1'
            then
              data_tx_r <= tx_tdata_i;
            end if;

            if (burst_ok = '1')
            then
              -- Burst : next byte at once
              tx_tready_r <= cmd_enable_tx_r;
              rx_push_r   <= cmd_enable_rx_r;

              if byte_last = '0'
              then
                cnt_byte_r   <= cnt_byte_r-1;
              else
                -- KEEP command
                cmd_tready_r <= '1';
                cmd_tlast_r  <= cmd_tlast_i;
                cnt_byte_r   <= unsigned(cmd_nb_bytes_i);
              end if;
            else
              state_r <= POSTAMBLE;
            end if;
          end if;

        -----------------------------------------------------------------------
        -- POSTAMBLE State
        -- Write in RX fifo (if possible)
        -- Check if last word or stop transfert  
        -----------------------------------------------------------------------
        when POSTAMBLE =>
          -- Push in fifo rx (once the last bit is sampled)
          if not ((cmd_enable_rx_r = '1') and rx_tvalid_r = '1') and
             rx_late_r = '0' and rx_capture_r = '0'
          then
            -- WARNING : OVERWRITE FIFO
            if (cmd_enable_rx_r = '1')
            then
              rx_tvalid_r <= '1'; -- Valid
              rx_tdata_r  <= data_rx_r;
            end if;

            -- Last BYTE ?
            if (byte_last = '1')
            then
              -- After byte disable cs or not
              if (cmd_tlast_r = '1')
              then
                -- Finish Transaction, CS go to inactive
                state_r      <= DONE;
              else
                -- Finish Transfer, continue transaction (CS is again active) and wait Command
                state_r      <= IDLE;
              end if;

            else
              -- Not Last Byte, continue transfert
              cnt_byte_r  <= cnt_byte_r-1;
              state_r     <= START;
            end if;
          end if;     
        -----------------------------------------------------------------------
        -- DONE State
        -- Unset the CS_B
        -----------------------------------------------------------------------
        when DONE =>
          if (bit_sample = '1')
          then
            -- End of transaction
            cs_b_r      <= '1';
            cs_high_cnt_r <= CS_HIGH_MIN_CYCLES;
            io_oe_r     <= (others => '0');
            io_o_r      <= (others => '0');
            state_r     <= IDLE;

            if HANDLE_HOLD_WP = true 
            then
              io_oe_r(SPI_IO_HOLD_B) <= '1';
              io_oe_r(SPI_IO_WP_B  ) <= '1';
              io_o_r (SPI_IO_HOLD_B) <= '1'; -- HOLD# inactive
              io_o_r (SPI_IO_WP_B  ) <= '1'; -- WP#   inactive
            end if;

          end if;
      end case;

      -- Late RX sampling : the bit sampled on bit_sample is taken by the io_i
      -- input registers on the clk_i edge of the next shift edge (the slave
      -- has one SCLK period to answer), then shifted in data_rx_r
      if RX_LATE_SAMPLE = true
      then
        rx_capture_r <= '0';

        if (rx_late_r = '1' and bit_shift = '1')
        then
          rx_late_r    <= '0';
          rx_capture_r <= '1';
        end if;

        if (rx_capture_r = '1')
        then
          data_rx_r <= data_rx_next;
        end if;
      else
        rx_late_r    <= '0';
        rx_capture_r <= '0';
      end if;

      -- Burst : push in fifo rx while the next byte starts. rx_tdata_r is free
      -- (next_rx_ok).
      if (rx_push_r = '1' and (RX_LATE_SAMPLE = false or rx_capture_r = '1'))
      then
        rx_push_r   <= '0';
        rx_tvalid_r <= '1'; -- Valid

        -- Late sampling : the last bits are still in the input registers
        if RX_LATE_SAMPLE = true
        then
          rx_tdata_r <= data_rx_next;
        else
          rx_tdata_r <= data_rx_r;
        end if;
      end if;

    end if;
  end process;

  -----------------------------------------------------------------------------
  -- RX input registers (IOB) for the late sampling
  -----------------------------------------------------------------------------
  gen_rx_late_sample: if RX_LATE_SAMPLE = true
  generate
    process(clk_i)
    begin
      if rising_edge(clk_i)
      then
        rx_io_r   <= io_i;
        rx_miso_r <= miso;
      end if;
    end process;
  end generate gen_rx_late_sample;

  gen_rx_late_sample_b: if RX_LATE_SAMPLE = false
  generate
    rx_io_r   <= (others => '0');
    rx_miso_r <= '0';
  end generate gen_rx_late_sample_b;

  -----------------------------------------------------------------------------
  -- Bit Counter
  -----------------------------------------------------------------------------
  cnt_bit_off        <= shift_left(to_unsigned(1, 4), to_integer(unsigned(cmd_size_r)));
  cnt_bit_r_next     <= cnt_bit_r + cnt_bit_off;

  -----------------------------------------------------------------------------
  -----------------------------------------------------------------------------
  -- Debug State
  -----------------------------------------------------------------------------
  state_is_IDLE      <= '1' when state_r = IDLE      else '0';
  state_is_START     <= '1' when state_r = START     else '0';
  state_is_TRANSFER  <= '1' when state_r = TRANSFER  else '0';
  state_is_POSTAMBLE <= '1' when state_r = POSTAMBLE else '0';
  state_is_DONE      <= '1' when state_r = DONE      else '0';

  -----------------------------------------------------------------------------
  -- Loopback
  -----------------------------------------------------------------------------
  miso <= io_o_r(0) when cfg_loopback_i = '1' else
          io_i  (1);

  -----------------------------------------------------------------------------
  -- Output assignments
  -----------------------------------------------------------------------------
  sclk_o       <= sclk_r xor cfg_cpol_i; -- need cgate
  cs_b_o       <= cs_b_r;

  sclk_oe_o    <= sclk_oe_r;
  cs_b_oe_o    <= cs_b_oe_r;
  io_o         <= io_o_r;
  io_oe_o      <= io_oe_r;

  tx_tready_o  <= tx_tready_r;
  rx_tdata_o   <= rx_tdata_r ;
  rx_tvalid_o  <= rx_tvalid_r;
  cmd_tready_o <= cmd_tready_r;

  busy_o       <= '0' when (state_r = IDLE and cs_b_r = '1') else
                  '1';
end architecture rtl;
 
