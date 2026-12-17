-- test_resolution.vhd
-- Verifies multi-driver resolution.
library ieee;
use ieee.std_logic_1164.all;

entity test_resolution is
end entity;

architecture sim of test_resolution is
    signal s : std_logic := 'Z';
begin
    -- Two concurrent assignments create two drivers
    s <= '0';
    s <= '1';

    process
    begin
        -- Wait for one delta cycle for drivers to update and resolution to run
        wait for 0 fs;
        -- '0' and '1' resolving in std_logic is 'X'
        assert s = 'X' report "FAILED: Multi-driver resolution" severity error;
        report "PASSED: Multi-driver resolution";
        wait;
    end process;
end architecture;
