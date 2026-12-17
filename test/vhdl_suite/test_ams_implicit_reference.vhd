-- test_ams_implicit_reference.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_implicit_reference is
end entity;

architecture sim of test_ams_implicit_reference is
    terminal p_node : electrical;
    -- Across quantity relative to implicit reference (ground)
    quantity v across p_node;
    quantity i through p_node to ground;
begin
    i == 0.05;
    v == i * 100.0;

    process
    begin
        wait for 10 fs;
        assert abs(v - 5.0) < 0.05 report "FAIL: implicit reference voltage mismatch" severity error;

        report "PASSED: VHDL-AMS implicit reference branch quantity";
        wait;
    end process;
end architecture;
