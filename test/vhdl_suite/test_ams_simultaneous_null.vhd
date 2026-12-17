-- test_ams_simultaneous_null.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_simultaneous_null is
end entity;

architecture sim of test_ams_simultaneous_null is
    terminal p_in : electrical;
    quantity v across i through p_in to ground;
    signal clamp_active : boolean := true;
begin
    i == 1.0;

    -- Clamped when true; unconstrained (null equation) when false
    if clamp_active use
        v == 0.0;
    else use
        null;
    end use;

    process
    begin
        wait for 10 fs;
        assert abs(v) < 0.01 report "FAIL: clamp active mismatch" severity error;

        clamp_active <= false;
        wait for 10 fs;

        report "PASSED: VHDL-AMS simultaneous null statement";
        wait;
    end process;
end architecture;
