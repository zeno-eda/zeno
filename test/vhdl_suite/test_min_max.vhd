-- test_min_max.vhd
-- Tests VHDL-2008 minimum/maximum functions from ieee.numeric_std.
-- Translated from vhdl_2008/tb_min_max.vhd

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_min_max is
end entity test_min_max;

architecture tb of test_min_max is
  function min_max(vec : unsigned(3 downto 0); check_max : boolean)
    return unsigned is
    variable res       : unsigned(3 downto 0);
    variable ref_value : unsigned(3 downto 0) := "1100";
  begin
    if check_max = true then
      res := maximum(vec, ref_value);
    else
      res := minimum(vec, ref_value);
    end if;
    return res;
  end function;
begin
  process is
    variable test_value : unsigned(3 downto 0) := "1111"; -- 15
    variable ref_value  : unsigned(3 downto 0) := "1100"; -- 12
  begin
    -- maximum("1111", "1100") = "1111"
    assert min_max(test_value, true) = test_value
      report "FAILED: maximum(""1111"", ""1100"") should be ""1111""" severity failure;
    -- minimum("1111", "1100") = "1100"
    assert min_max(test_value, false) = ref_value
      report "FAILED: minimum(""1111"", ""1100"") should be ""1100""" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
