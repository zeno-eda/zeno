/*
This is a compliance test for block comments.
Block comments (/* ... */) are only defined starting in VHDL-2008.
*/

-- test_block_comments.vhd
-- Tests that block comment syntax is accepted by the parser.
-- Translated from vhdl_2008/tb_block_comments.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_block_comments is
end entity test_block_comments;

architecture tb of test_block_comments is
begin
  process is
  begin
    -- If we got here, block comments were parsed successfully.
    report "PASSED";
    wait;
  end process;
end architecture tb;
