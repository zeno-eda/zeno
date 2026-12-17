-- test_ams_procedural.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_procedural is
end entity;

architecture sim of test_ams_procedural is
    terminal p_in : electrical;
    quantity v across i through p_in to ground;
begin
    i == 2.0;

    -- Procedural simultaneous block
    procedural is
        variable r_val : real;
    begin
        r_val := 250.0;
        v := i * r_val;
    end procedural;

    process
    begin
        wait for 10 fs;
        -- v = 2.0 * 250.0 = 500.0 V
        assert abs(v - 500.0) < 0.5 report "FAIL: procedural block voltage mismatch" severity error;

        report "PASSED: VHDL-AMS simultaneous procedural";
        wait;
    end process;
end architecture;
