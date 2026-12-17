-- test_hex_code.vhd
-- Tests VHDL-2008 sized hex bit-string literals used as function arguments.
-- 6x"3d" is a 6-bit vector. x"3d" is an 8-bit vector.
-- The function compares its argument against the 6-bit value.
-- Translated from vhdl_2008/tb_hex_code.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_hex_code is
end entity test_hex_code;

architecture tb of test_hex_code is
  function hex_code(x : std_logic_vector) return boolean is
  begin
    if x = 6x"3d" then
      return true;
    else
      return false;
    end if;
  end function;
begin
  process is
  begin
    -- 6x"3d" is 6 bits ("111101"); the function compares against 6x"3d" => true
    assert hex_code(6x"3d") = true
      report "FAILED: hex_code(6x""3d"") should be true" severity failure;

    -- x"3d" is 8 bits ("00111101"); does not equal 6-bit 6x"3d" => false
    assert hex_code(x"3d") = false
      report "FAILED: hex_code(x""3d"") should be false (width mismatch)" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
