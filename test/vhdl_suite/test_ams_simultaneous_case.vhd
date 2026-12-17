-- test_ams_simultaneous_case.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_simultaneous_case is
end entity;

architecture sim of test_ams_simultaneous_case is
    terminal p_in : electrical;
    quantity v across i through p_in to ground;
    signal sel : integer := 0;
begin
    i == 1.0;

    -- Simultaneous case statement: case ... use ... end case;
    case sel use
        when 0 =>
            v == i * 50.0;
        when 1 =>
            v == i * 100.0;
        when 2 =>
            v == i * 200.0;
        when others =>
            v == i * 500.0;
    end case;

    process
    begin
        wait for 10 fs;
        assert abs(v - 50.0) < 0.1 report "FAIL: sel 0 mismatch" severity error;

        sel <= 1;
        wait for 10 fs;
        assert abs(v - 100.0) < 0.1 report "FAIL: sel 1 mismatch" severity error;

        sel <= 2;
        wait for 10 fs;
        assert abs(v - 200.0) < 0.1 report "FAIL: sel 2 mismatch" severity error;

        sel <= 99;
        wait for 10 fs;
        assert abs(v - 500.0) < 0.1 report "FAIL: sel others mismatch" severity error;

        report "PASSED: VHDL-AMS simultaneous case";
        wait;
    end process;
end architecture;
