-- test_expression_port_maps.vhd
-- Tests VHDL-2008 expressions in port maps (e.g. `ina => (ina or inb)`).
-- Translated from vhdl_2008/tb_expression_port_maps.vhd

library ieee;
use ieee.std_logic_1164.all;

entity expression_port_maps is
  port (
    ina  : in  std_logic;
    outa : out std_logic
  );
end expression_port_maps;

architecture dut_arch of expression_port_maps is
begin
  outa <= ina;
end dut_arch;

library ieee;
use ieee.std_logic_1164.all;

entity test_expression_port_maps is
end entity;

architecture arch of test_expression_port_maps is
  signal ina  : std_logic;
  signal inb  : std_logic;
  signal outa : std_logic;
begin
  dut_inst : entity work.expression_port_maps
    port map (ina => (ina or inb), outa => outa);

  process is
  begin
    ina  <= '1';
    inb  <= '0';
    wait for 1 fs;
    assert outa = '1'
      report "FAILED: (ina='1') or (inb='0') through port map should yield '1'" severity failure;

    ina  <= '0';
    inb  <= '0';
    wait for 1 fs;
    assert outa = '0'
      report "FAILED: (ina='0') or (inb='0') through port map should yield '0'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
