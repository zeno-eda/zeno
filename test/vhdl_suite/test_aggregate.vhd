-- test_aggregate.vhd
-- Tests VHDL-2008 aggregate targets (tuple) in a function.
-- Translated from vhdl_2008/tb_aggregate.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_aggregate is
end entity test_aggregate;

architecture tb of test_aggregate is
  function aggregate(x : std_logic_vector) return std_logic is
    variable temp  : std_logic_vector(1 downto 0);
    variable temp2 : std_logic;
  begin
    (temp, temp2) := x;
    return temp2;
  end function;
begin
  process is
  begin
    assert aggregate("110") = '0'
      report "FAILED: aggregate(""110"") should be '0'" severity failure;
    assert aggregate("001") = '1'
      report "FAILED: aggregate(""001"") should be '1'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
