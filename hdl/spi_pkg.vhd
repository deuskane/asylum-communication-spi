library IEEE;
use     IEEE.STD_LOGIC_1164.ALL;
use     IEEE.NUMERIC_STD.ALL;
library asylum;
use     asylum.sbi_pkg.all;

package spi_pkg is

constant SPI_IO_MOSI      : natural := 0;
constant SPI_IO_MISO      : natural := 1;
constant SPI_IO_WP_B      : natural := 2;
constant SPI_IO_HOLD_B    : natural := 3;

-- [COMPONENT_INSERT][BEGIN]
component sbi_SPI is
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

end component sbi_SPI;

component spi_master is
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
end component spi_master;

-- [COMPONENT_INSERT][END]

end spi_pkg;
