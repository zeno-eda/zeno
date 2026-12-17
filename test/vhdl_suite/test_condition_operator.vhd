-- test_condition_operator.vhd
-- Tests the VHDL-2008 condition operator (??) and implicit condition conversion
-- for std_logic values in if-conditions.
-- Translated from vhdl_2008/tb_condition_operator.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_condition_operator is
end entity test_condition_operator;

architecture tb of test_condition_operator is
begin
  process is
  begin
    -- Explicit condition operator (??)
    assert (?? std_logic'('1')) = true
      report "FAILED: ?? '1' should be true" severity failure;
    assert (?? bit'('1')) = true
      report "FAILED: ?? bit'1' should be true" severity failure;
    assert (?? std_logic'('H')) = true
      report "FAILED: ?? 'H' should be true" severity failure;

    assert (?? std_logic'('0')) = false
      report "FAILED: ?? '0' should be false" severity failure;
    assert (?? bit'('0')) = false
      report "FAILED: ?? bit'0' should be false" severity failure;
    assert (?? std_logic'('L')) = false
      report "FAILED: ?? 'L' should be false" severity failure;
    assert (?? std_logic'('U')) = false
      report "FAILED: ?? 'U' should be false" severity failure;
    assert (?? std_logic'('W')) = false
      report "FAILED: ?? 'W' should be false" severity failure;
    assert (?? std_logic'('X')) = false
      report "FAILED: ?? 'X' should be false" severity failure;
    assert (?? std_logic'('Z')) = false
      report "FAILED: ?? 'Z' should be false" severity failure;
    assert (?? std_logic'('-')) = false
      report "FAILED: ?? '-' should be false" severity failure;

    -- Implicit condition operator (std_logic used directly in if)
    if std_logic'('1') then
      null;
    else
      assert false report "FAILED: implicit '1' should be true" severity failure;
    end if;

    if bit'('1') then
      null;
    else
      assert false report "FAILED: implicit bit'1' should be true" severity failure;
    end if;

    if std_logic'('H') then
      null;
    else
      assert false report "FAILED: implicit 'H' should be true" severity failure;
    end if;

    if std_logic'('0') then
      assert false report "FAILED: implicit '0' should be false" severity failure;
    end if;

    if bit'('0') then
      assert false report "FAILED: implicit bit'0' should be false" severity failure;
    end if;

    if std_logic'('L') then
      assert false report "FAILED: implicit 'L' should be false" severity failure;
    end if;

    if std_logic'('U') then
      assert false report "FAILED: implicit 'U' should be false" severity failure;
    end if;

    if std_logic'('W') then
      assert false report "FAILED: implicit 'W' should be false" severity failure;
    end if;

    if std_logic'('X') then
      assert false report "FAILED: implicit 'X' should be false" severity failure;
    end if;

    if std_logic'('Z') then
      assert false report "FAILED: implicit 'Z' should be false" severity failure;
    end if;

    if std_logic'('-') then
      assert false report "FAILED: implicit '-' should be false" severity failure;
    end if;

    report "PASSED";
    wait;
  end process;
end architecture tb;
