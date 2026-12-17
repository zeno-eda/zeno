-- test_read_out_port.vhd
-- Tests VHDL-2008 reading from an 'out' port within the DUT architecture
-- (previously 'out' ports could not be read in VHDL-93).
-- Translated from vhdl_2008/tb_read_out_port.vhd

library ieee;
use ieee.std_logic_1164.all;

entity read_out_port is
  port (
    ina  : in  std_logic;
    outa : out std_logic;
    outb : out std_logic
  );
end read_out_port;

architecture dut_arch of read_out_port is
begin
  outa <= ina;
  -- Reading outa (an 'out' port) inside the architecture — VHDL-2008 feature.
  outb <= not outa;
end dut_arch;

library ieee;
use ieee.std_logic_1164.all;

entity test_read_out_port is
end entity;

architecture arch of test_read_out_port is
  signal ina  : std_logic;
  signal outa : std_logic;
  signal outb : std_logic;
begin
  dut_inst : entity work.read_out_port
    port map (ina => ina, outa => outa, outb => outb);

  process is
  begin
    ina <= '1';
    wait for 1 fs;
    assert outa = '1'
      report "FAILED: outa should be '1' when ina='1'" severity failure;
    assert outb = '0'
      report "FAILED: outb should be '0' (not outa) when ina='1'" severity failure;

    ina <= '0';
    wait for 1 fs;
    assert outa = '0'
      report "FAILED: outa should be '0' when ina='0'" severity failure;
    assert outb = '1'
      report "FAILED: outb should be '1' (not outa) when ina='0'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
