-- test_generic_packages_on_entity.vhd
-- Tests VHDL-2008 generic packages as entity generics (passing a package instance
-- to an entity's generic map).
-- Translated from vhdl_2008/tb_generic_packages_on_entity.vhd

library ieee;
use ieee.std_logic_1164.all;

package mux is
  generic (
    MUX_DATA_SIZE : natural
  );
  subtype mux_data is std_logic_vector(MUX_DATA_SIZE-1 downto 0);
  type mux_data_array is array (natural range <>) of mux_data;
end package;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity multiplexer is
  generic (
    MUX_DATA_SIZE : natural;
    MUX_CTRL_SIZE : natural;
    package mux_g is new work.mux generic map (MUX_DATA_SIZE => MUX_DATA_SIZE)
  );
  port (
    MUX_CTRL : in  std_logic_vector(MUX_CTRL_SIZE-1 downto 0);
    MUX_IN   : in  mux_g.mux_data_array(0 to 2**MUX_CTRL_SIZE-1);
    MUX_OUT  : out mux_g.mux_data
  );
end entity;

architecture multiplexer_arch of multiplexer is
begin
  MUX_OUT <= MUX_IN(to_integer(unsigned(MUX_CTRL)));
end architecture;

library ieee;
use ieee.std_logic_1164.all;

entity test_generic_packages_on_entity is
end entity;

architecture tb of test_generic_packages_on_entity is
  constant MUX_DATA_SIZE : natural := 2;
  constant MUX_CTRL_SIZE : natural := 2;
  package mux_g is new work.mux generic map (MUX_DATA_SIZE => MUX_DATA_SIZE);

  signal MUX_CTRL : std_logic_vector(MUX_CTRL_SIZE-1 downto 0);
  signal MUX_IN   : mux_g.mux_data_array(0 to 2**MUX_CTRL_SIZE-1);
  signal MUX_OUT  : mux_g.mux_data;
begin
  U_multiplexer : entity work.multiplexer
    generic map (
      MUX_DATA_SIZE => MUX_DATA_SIZE,
      MUX_CTRL_SIZE => MUX_CTRL_SIZE,
      mux_g         => mux_g
    )
    port map (
      MUX_CTRL => MUX_CTRL,
      MUX_IN   => MUX_IN,
      MUX_OUT  => MUX_OUT
    );

  process is
  begin
    -- Drive inputs: select channel 1 ("01") from {11, 10, 01, 00}
    MUX_CTRL    <= "01";
    MUX_IN(0)   <= "11";
    MUX_IN(1)   <= "10";
    MUX_IN(2)   <= "01";
    MUX_IN(3)   <= "00";
    wait for 10 ns;
    assert MUX_OUT = "10"
      report "FAILED: MUX_OUT should be MUX_IN(1)=""10"" when CTRL=""01""" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
