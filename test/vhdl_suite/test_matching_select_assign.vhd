-- test_matching_select_assign.vhd
-- Verifies VHDL-2008 matching selected signal assignment (with ... select?).

library ieee;
use ieee.std_logic_1164.all;

entity test_matching_select_assign is
end entity test_matching_select_assign;

architecture sim of test_matching_select_assign is
    signal sel      : std_logic_vector(2 downto 0) := "000";
    signal conc_out : integer := 0;
begin
    -- Concurrent matching select
    with sel select?
        conc_out <= 100 when "1--",
                    200 when "01-",
                    300 when "001",
                    999 when others;

    process
    begin
        -- "000" should hit others -> 999
        sel <= "000";
        wait for 1 ns;
        assert conc_out = 999 report "FAILED: sel 000" severity failure;

        -- "001" should hit "001" -> 300
        sel <= "001";
        wait for 1 ns;
        assert conc_out = 300 report "FAILED: sel 001" severity failure;

        -- "010" should hit "01-" -> 200
        sel <= "010";
        wait for 1 ns;
        assert conc_out = 200 report "FAILED: sel 010" severity failure;

        -- "011" should hit "01-" -> 200
        sel <= "011";
        wait for 1 ns;
        assert conc_out = 200 report "FAILED: sel 011" severity failure;

        -- "100" should hit "1--" -> 100
        sel <= "100";
        wait for 1 ns;
        assert conc_out = 100 report "FAILED: sel 100" severity failure;

        -- "111" should hit "1--" -> 100
        sel <= "111";
        wait for 1 ns;
        assert conc_out = 100 report "FAILED: sel 111" severity failure;

        report "PASSED: test_matching_select_assign";
        wait;
    end process;
end architecture sim;
