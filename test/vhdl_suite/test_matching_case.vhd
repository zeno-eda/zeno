-- test_matching_case.vhd
-- Tests VHDL-2008 matching case statement (case? ... when "1--" =>).
-- Translated from vhdl_2008/tb_matching_case.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_matching_case is
end entity test_matching_case;

architecture tb of test_matching_case is
  function check_case(x : std_logic_vector) return boolean is
  begin
    case? x is
      when "1--" => return true;
      when "01-" => return true;
      when "001" => return true;
      when others => return false;
    end case?;
  end function;
begin
  process is
  begin
    -- "110" matches "1--" => true
    assert check_case("110") = true
      report "FAILED: check_case(""110"") should be true (matches ""1--"")" severity failure;
    -- "100" matches "1--" => true
    assert check_case("100") = true
      report "FAILED: check_case(""100"") should be true (matches ""1--"")" severity failure;
    -- "101" matches "1--" => true
    assert check_case("101") = true
      report "FAILED: check_case(""101"") should be true (matches ""1--"")" severity failure;
    -- "000" matches none of the above => false
    assert check_case("000") = false
      report "FAILED: check_case(""000"") should be false" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
