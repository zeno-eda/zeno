-- test_numeric_std_unsigned_2008.vhd
-- Tests ieee.numeric_std_unsigned: arithmetic on std_logic_vector via use clause.
-- This is distinct from the pre-existing test_numeric_std_unsigned.vhd which is
-- a simpler compile-only test.
-- Translated from vhdl_2008/tb_numeric_std_unsigned.vhd

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.to_unsigned;
use ieee.numeric_std_unsigned.all;

entity test_numeric_std_unsigned_2008 is
end entity;

architecture tb of test_numeric_std_unsigned_2008 is
begin
  process is
    constant a          : integer := 2;
    constant b          : integer := 5;
    variable a_slv      : std_logic_vector(3 downto 0) :=
                            std_logic_vector(to_unsigned(a, 4));
    variable b_slv      : std_logic_vector(3 downto 0) :=
                            std_logic_vector(to_unsigned(b, 4));
    variable result_slv : std_logic_vector(3 downto 0) := "0000";
  begin
    -- Increment (modulo 16)
    result_slv := a_slv + 1;
    assert to_integer(result_slv) = (a + 1) mod 16
      report "FAILED: increment std_logic_vector" severity failure;

    -- Addition (modulo 16)
    result_slv := a_slv + b_slv;
    assert to_integer(result_slv) = (a + b) mod 16
      report "FAILED: add std_logic_vector" severity failure;

    -- Subtraction with modular wrap (2 - 5 = -3 mod 16 = 13)
    result_slv := a_slv - b_slv;
    assert to_integer(result_slv) = (a - b) mod 16
      report "FAILED: subtract std_logic_vector" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
