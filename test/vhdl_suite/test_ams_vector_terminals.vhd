-- test_ams_vector_terminals.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_vector_terminals is
end entity;

architecture sim of test_ams_vector_terminals is
    -- Vector of terminals
    nature electrical_pair is array (0 to 1) of electrical;
    terminal bus_t : electrical_pair;
    -- Branch quantities across elements of the vector terminal
    quantity v0 across i0 through bus_t(0) to ground;
    quantity v1 across i1 through bus_t(1) to ground;
begin
    v0 == 3.3;
    v1 == 5.0;

    process
    begin
        wait for 10 fs;
        assert abs(v0 - 3.3) < 0.05 report "FAIL: v0 mismatch" severity error;
        assert abs(v1 - 5.0) < 0.05 report "FAIL: v1 mismatch" severity error;

        report "PASSED: VHDL-AMS vector terminal array";
        wait;
    end process;
end architecture;
