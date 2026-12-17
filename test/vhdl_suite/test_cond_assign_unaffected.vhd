-- test_cond_assign_unaffected.vhd
-- Verifies conditional signal assignments using the VHDL 'unaffected' keyword.

library ieee;
use ieee.std_logic_1164.all;

entity test_cond_assign_unaffected is
end entity test_cond_assign_unaffected;

architecture sim of test_cond_assign_unaffected is
    signal enable : std_logic := '0';
    signal sig1   : integer := 0;

    signal sel    : std_logic_vector(1 downto 0) := "00";
    signal sig2   : integer := 0;
begin
    -- Simple unaffected
    sig1 <= 10 when enable = '1' else unaffected;

    -- Multi-branch with intermediate unaffected
    sig2 <= 100 when sel = "01" else
            unaffected when sel = "10" else
            200 when sel = "11" else
            0;

    process
    begin
        -- Step 1: Initial state (enable='0', sel="00")
        wait for 1 ns;
        assert sig1 = 0 report "FAILED: sig1 initial" severity failure;
        assert sig2 = 0 report "FAILED: sig2 initial" severity failure;

        -- Step 2: enable='1', drive sig1 to 10
        enable <= '1';
        wait for 1 ns;
        assert sig1 = 10 report "FAILED: sig1 enabled" severity failure;

        -- Step 3: enable='0', sig1 must remain 10 (unaffected)
        enable <= '0';
        wait for 1 ns;
        assert sig1 = 10 report "FAILED: sig1 unaffected" severity failure;

        -- Step 4: test sig2 multi-branch unaffected
        sel <= "01";
        wait for 1 ns;
        assert sig2 = 100 report "FAILED: sig2 sel 01" severity failure;

        -- sel="10": should hit unaffected and keep 100
        sel <= "10";
        wait for 1 ns;
        assert sig2 = 100 report "FAILED: sig2 unaffected" severity failure;

        -- sel="11": should change to 200
        sel <= "11";
        wait for 1 ns;
        assert sig2 = 200 report "FAILED: sig2 sel 11" severity failure;

        -- sel="00": should hit fallback 0
        sel <= "00";
        wait for 1 ns;
        assert sig2 = 0 report "FAILED: sig2 sel 00" severity failure;

        report "PASSED: test_cond_assign_unaffected";
        wait;
    end process;
end architecture sim;
