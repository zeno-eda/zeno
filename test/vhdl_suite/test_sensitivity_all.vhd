-- test_sensitivity_all.vhd
-- Tests VHDL-2008 'process(all)' sensitivity list, which makes the process
-- sensitive to all signals read within its body.
-- Translated from vhdl_2008/tb_sensitivity_all.vhd

library ieee;
use ieee.std_logic_1164.all;

entity dut_sensitivity_all is
  port (
    in_a  : in  std_logic;
    in_b  : in  std_logic;
    in_c  : in  std_logic;
    out_a : out std_logic
  );
end dut_sensitivity_all;

architecture dut_arch of dut_sensitivity_all is
begin
  -- process(all): auto-sensitive to in_a, in_b, in_c
  proc : process(all) is
  begin
    out_a <= in_a and in_b and in_c;
  end process;
end dut_arch;

library ieee;
use ieee.std_logic_1164.all;

entity test_sensitivity_all is
end entity;

architecture arch of test_sensitivity_all is
  signal in_a  : std_logic;
  signal in_b  : std_logic;
  signal in_c  : std_logic;
  signal out_a : std_logic;
begin
  dut_inst : entity work.dut_sensitivity_all
    port map (in_a => in_a, in_b => in_b, in_c => in_c, out_a => out_a);

  process is
  begin
    in_a <= '1';
    in_b <= '1';
    in_c <= '1';
    wait for 1 fs;
    assert out_a = '1'
      report "FAILED: out_a should be '1' when all inputs are '1'" severity failure;

    in_c <= '0';
    wait for 1 fs;
    assert out_a = '0'
      report "FAILED: out_a should be '0' when in_c='0'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
