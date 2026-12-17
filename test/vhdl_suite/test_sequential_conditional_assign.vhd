-- test_sequential_conditional_assign.vhd
-- Verifies VHDL-2008 sequential conditional signal assignment within a process.

library ieee;
use ieee.std_logic_1164.all;

entity test_sequential_conditional_assign is
end entity test_sequential_conditional_assign;

architecture sim of test_sequential_conditional_assign is
    signal mode    : integer := 0;
    signal sig_out : integer := 0;
begin
    process
    begin
        -- Initial check
        mode <= 0;
        sig_out <= 100 when mode = 1 else
                   200 when mode = 2 else
                   300 when mode = 3 else
                   999;
        wait for 1 ns;
        assert sig_out = 999 report "FAILED: mode 0 fallback" severity failure;

        -- Test branch 1
        mode <= 1;
        wait for 1 ns;
        sig_out <= 100 when mode = 1 else
                   200 when mode = 2 else
                   300 when mode = 3 else
                   999;
        wait for 1 ns;
        assert sig_out = 100 report "FAILED: mode 1 branch" severity failure;

        -- Test branch 2
        mode <= 2;
        wait for 1 ns;
        sig_out <= 100 when mode = 1 else
                   200 when mode = 2 else
                   300 when mode = 3 else
                   999;
        wait for 1 ns;
        assert sig_out = 200 report "FAILED: mode 2 branch" severity failure;

        -- Test branch 3
        mode <= 3;
        wait for 1 ns;
        sig_out <= 100 when mode = 1 else
                   200 when mode = 2 else
                   300 when mode = 3 else
                   999;
        wait for 1 ns;
        assert sig_out = 300 report "FAILED: mode 3 branch" severity failure;

        -- Test with expressions on RHS
        sig_out <= (mode * 10) when mode > 2 else
                   (mode * 5)  when mode > 0 else
                   0;
        wait for 1 ns;
        assert sig_out = 30 report "FAILED: RHS expression branch" severity failure;

        report "PASSED: test_sequential_conditional_assign";
        wait;
    end process;
end architecture sim;
