-- test_array_scalar.vhd
-- Tests VHDL-2008 mixed array/scalar operations (std_logic_vector xor std_logic).
-- Translated from vhdl_2008/tb_array_scalar.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_array_scalar is
end entity test_array_scalar;

architecture tb of test_array_scalar is
  function mix_array_scalar(x : std_logic_vector; y : std_logic)
    return std_logic_vector is
  begin
    return (x xor y);
  end function;
begin
  process is
    variable res : std_logic_vector(3 downto 0) := "0101";
    variable x   : std_logic_vector(3 downto 0) := "1010";
    variable y   : std_logic := '1';
  begin
    -- "1010" xor '1' should give "0101"
    assert mix_array_scalar(x, y) = res
      report "FAILED: mix_array_scalar(""1010"", '1') should be ""0101""" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
