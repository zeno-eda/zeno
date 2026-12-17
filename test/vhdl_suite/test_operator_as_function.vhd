-- test_operator_as_function.vhd
-- Verifies parsing and simulation of operators called as functions with prefix notation.

library ieee;
use ieee.std_logic_1164.all;

entity test_operator_as_function is
end entity test_operator_as_function;

architecture sim of test_operator_as_function is
    signal a        : std_logic := '1';
    signal b        : std_logic := '1';
    signal res_and  : std_logic;
    signal res_xor  : std_logic;
    signal res_nand : std_logic;
begin
    process
    begin
        res_and  <= "and"(a, b);
        res_xor  <= "xor"(a, b);
        res_nand <= "nand"(a, b);
        wait for 1 ns;
        assert res_and = '1'  report "FAILED: and(1, 1)" severity failure;
        assert res_xor = '0'  report "FAILED: xor(1, 1)" severity failure;
        assert res_nand = '0' report "FAILED: nand(1, 1)" severity failure;

        b <= '0';
        wait for 1 ns;
        res_and  <= "and"(a, b);
        res_xor  <= "xor"(a, b);
        res_nand <= "nand"(a, b);
        wait for 1 ns;
        assert res_and = '0'  report "FAILED: and(1, 0)" severity failure;
        assert res_xor = '1'  report "FAILED: xor(1, 0)" severity failure;
        assert res_nand = '1' report "FAILED: nand(1, 0)" severity failure;

        report "PASSED: test_operator_as_function";
        wait;
    end process;
end architecture sim;
