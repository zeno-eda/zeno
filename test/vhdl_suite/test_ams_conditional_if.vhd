-- test_ams_conditional_if.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_conditional_if is
end entity;

architecture sim of test_ams_conditional_if is
    terminal p_in : electrical;
    quantity v across i through p_in to ground;
    signal mode : bit := '0';
begin
    -- 1.0 A current applied
    i == 1.0;

    -- Conditional resistance: 100 ohms in mode '0', 1000 ohms in mode '1'
    if mode = '0' use
        v == i * 100.0;
    else use
        v == i * 1000.0;
    end use;

    process
    begin
        wait for 10 fs;
        -- mode 0: v = 100.0 V
        assert abs(v - 100.0) < 0.1 report "FAIL: mode 0 resistance mismatch" severity error;

        mode <= '1';
        wait for 10 fs;
        -- mode 1: v = 1000.0 V
        assert abs(v - 1000.0) < 1.0 report "FAIL: mode 1 resistance mismatch" severity error;

        report "PASSED: VHDL-AMS simultaneous conditional if";
        wait;
    end process;
end architecture;
