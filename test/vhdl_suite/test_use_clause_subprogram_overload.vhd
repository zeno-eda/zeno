-- test_use_clause_subprogram_overload.vhd
-- Verifies importing specific subprogram overloads by name in use clauses
-- imports all overloaded homographs into scope without ambiguity errors.

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.unsigned;
use ieee.numeric_std.signed;
use ieee.numeric_std.to_integer; -- Specific subprogram overload import!

entity test_use_clause_subprogram_overload is
end entity test_use_clause_subprogram_overload;

architecture sim of test_use_clause_subprogram_overload is
    signal u : unsigned(3 downto 0) := "1010"; -- 10
    signal s : signed(3 downto 0)   := "1110"; -- -2
begin
    process
    begin
        wait for 1 ns;
        -- Test to_integer(unsigned) overload
        assert to_integer(u) = 10 report "FAILED: to_integer(u)" severity failure;
        -- Test to_integer(signed) overload
        assert to_integer(s) = -2 report "FAILED: to_integer(s)" severity failure;

        report "PASSED: test_use_clause_subprogram_overload";
        wait;
    end process;
end architecture sim;
