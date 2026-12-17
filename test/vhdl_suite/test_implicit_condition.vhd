-- test_implicit_condition.vhd
-- Tests VHDL-2008 implicit condition conversion: std_logic used directly in if.
-- Translated from vhdl_2008/tb_implicit_condition.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_implicit_condition is
end entity test_implicit_condition;

architecture tb of test_implicit_condition is
  function check_case(x : std_logic) return boolean is
  begin
    if x then
      return true;
    else
      return false;
    end if;
  end function;
begin
  process is
  begin
    assert check_case('1') = true
      report "FAILED: check_case('1') should be true" severity failure;
    assert check_case('0') = false
      report "FAILED: check_case('0') should be false" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
