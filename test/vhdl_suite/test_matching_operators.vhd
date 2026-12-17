-- test_matching_operators.vhd
-- Tests all VHDL-2008 std_logic matching relational operators:
--   ?=  (matching equal)
--   ?/= (matching not equal)
--   ?<  (matching less than)
--   ?<= (matching less than or equal)
--   ?>  (matching greater than)
--   ?>= (matching greater than or equal)
-- Translated and combined from vhdl_2008/tb_matching_operator_{eq,ne,lt,le,gt,ge}.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_matching_operators is
end entity test_matching_operators;

architecture tb of test_matching_operators is
begin
  process is
  begin
    -- ===== Matching equality (?=) =====
    assert ('1' ?= '1') = '1'
      report "FAILED: '1' ?= '1' should be '1'" severity failure;
    assert ('1' ?= '0') = '0'
      report "FAILED: '1' ?= '0' should be '0'" severity failure;
    assert ('1' ?= 'H') = '1'
      report "FAILED: '1' ?= 'H' should be '1' (weak high)" severity failure;
    assert ('1' ?= '-') = '1'
      report "FAILED: '1' ?= '-' should be '1' (don't-care)" severity failure;
    assert ('1' ?= 'X') = 'X'
      report "FAILED: '1' ?= 'X' should be 'X'" severity failure;
    assert ('1' ?= 'W') = 'X'
      report "FAILED: '1' ?= 'W' should be 'X'" severity failure;
    assert ('1' ?= 'Z') = 'X'
      report "FAILED: '1' ?= 'Z' should be 'X'" severity failure;
    assert ('1' ?= 'U') = 'U'
      report "FAILED: '1' ?= 'U' should be 'U'" severity failure;

    -- ===== Matching inequality (?/=) =====
    assert ('1' ?/= '1') = '0'
      report "FAILED: '1' ?/= '1' should be '0'" severity failure;
    assert ('1' ?/= '0') = '1'
      report "FAILED: '1' ?/= '0' should be '1'" severity failure;
    assert ('1' ?/= 'H') = '0'
      report "FAILED: '1' ?/= 'H' should be '0' (weak high)" severity failure;
    assert ('1' ?/= '-') = '0'
      report "FAILED: '1' ?/= '-' should be '0' (don't-care)" severity failure;
    assert ('1' ?/= 'X') = 'X'
      report "FAILED: '1' ?/= 'X' should be 'X'" severity failure;
    assert ('1' ?/= 'W') = 'X'
      report "FAILED: '1' ?/= 'W' should be 'X'" severity failure;
    assert ('1' ?/= 'Z') = 'X'
      report "FAILED: '1' ?/= 'Z' should be 'X'" severity failure;
    assert ('1' ?/= 'U') = 'U'
      report "FAILED: '1' ?/= 'U' should be 'U'" severity failure;

    -- ===== Matching less than (?<) =====
    assert ('1' ?< '1') = '0'
      report "FAILED: '1' ?< '1' should be '0'" severity failure;
    assert ('0' ?< '1') = '1'
      report "FAILED: '0' ?< '1' should be '1'" severity failure;
    assert ('1' ?< '0') = '0'
      report "FAILED: '1' ?< '0' should be '0'" severity failure;
    assert ('L' ?< 'H') = '1'
      report "FAILED: 'L' ?< 'H' should be '1'" severity failure;
    assert ('1' ?< 'X') = 'X'
      report "FAILED: '1' ?< 'X' should be 'X'" severity failure;
    assert ('1' ?< 'W') = 'X'
      report "FAILED: '1' ?< 'W' should be 'X'" severity failure;
    assert ('1' ?< 'Z') = 'X'
      report "FAILED: '1' ?< 'Z' should be 'X'" severity failure;
    assert ('1' ?< 'U') = 'U'
      report "FAILED: '1' ?< 'U' should be 'U'" severity failure;

    -- ===== Matching less than or equal (?<=) =====
    assert ('1' ?<= '1') = '1'
      report "FAILED: '1' ?<= '1' should be '1'" severity failure;
    assert ('0' ?<= '1') = '1'
      report "FAILED: '0' ?<= '1' should be '1'" severity failure;
    assert ('1' ?<= '0') = '0'
      report "FAILED: '1' ?<= '0' should be '0'" severity failure;
    assert ('L' ?<= 'H') = '1'
      report "FAILED: 'L' ?<= 'H' should be '1'" severity failure;
    assert ('1' ?<= 'X') = 'X'
      report "FAILED: '1' ?<= 'X' should be 'X'" severity failure;
    assert ('1' ?<= 'W') = 'X'
      report "FAILED: '1' ?<= 'W' should be 'X'" severity failure;
    assert ('1' ?<= 'Z') = 'X'
      report "FAILED: '1' ?<= 'Z' should be 'X'" severity failure;
    assert ('1' ?<= 'U') = 'U'
      report "FAILED: '1' ?<= 'U' should be 'U'" severity failure;

    -- ===== Matching greater than (?>) =====
    assert ('1' ?> '1') = '0'
      report "FAILED: '1' ?> '1' should be '0'" severity failure;
    assert ('0' ?> '1') = '0'
      report "FAILED: '0' ?> '1' should be '0'" severity failure;
    assert ('1' ?> '0') = '1'
      report "FAILED: '1' ?> '0' should be '1'" severity failure;
    assert ('H' ?> 'L') = '1'
      report "FAILED: 'H' ?> 'L' should be '1'" severity failure;
    assert ('1' ?> 'X') = 'X'
      report "FAILED: '1' ?> 'X' should be 'X'" severity failure;
    assert ('1' ?> 'W') = 'X'
      report "FAILED: '1' ?> 'W' should be 'X'" severity failure;
    assert ('1' ?> 'Z') = 'X'
      report "FAILED: '1' ?> 'Z' should be 'X'" severity failure;
    assert ('1' ?> 'U') = 'U'
      report "FAILED: '1' ?> 'U' should be 'U'" severity failure;

    -- ===== Matching greater than or equal (?>=) =====
    assert ('1' ?>= '1') = '1'
      report "FAILED: '1' ?>= '1' should be '1'" severity failure;
    assert ('0' ?>= '1') = '0'
      report "FAILED: '0' ?>= '1' should be '0'" severity failure;
    assert ('1' ?>= '0') = '1'
      report "FAILED: '1' ?>= '0' should be '1'" severity failure;
    assert ('H' ?>= 'L') = '1'
      report "FAILED: 'H' ?>= 'L' should be '1'" severity failure;
    assert ('1' ?>= 'X') = 'X'
      report "FAILED: '1' ?>= 'X' should be 'X'" severity failure;
    assert ('1' ?>= 'W') = 'X'
      report "FAILED: '1' ?>= 'W' should be 'X'" severity failure;
    assert ('1' ?>= 'Z') = 'X'
      report "FAILED: '1' ?>= 'Z' should be 'X'" severity failure;
    assert ('1' ?>= 'U') = 'U'
      report "FAILED: '1' ?>= 'U' should be 'U'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
