library ieee,work;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use ieee.math_real.all;
use std.textio.all;

entity test_to_integer is
end entity;

architecture sim of test_to_integer is

   signal star : signed(7 downto 0) := X"2A";

begin
    process
        variable oline: line;
	variable c: character;
    begin
        wait for 1 fs;
        c := character'val(to_integer(unsigned(star)));
	assert c = '*' report "FAILED: to_integer didn't cast character correctly" severity error;

        report "PASSED: to_integer test";
        wait;
    end process;
end architecture;
