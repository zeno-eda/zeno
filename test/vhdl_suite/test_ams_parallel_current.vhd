-- test_ams_parallel_current.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_parallel_current is
end entity;

architecture sim of test_ams_parallel_current is
    terminal node_top : electrical;
    -- Branch quantities
    -- Current source of 3.0 A into node_top from ground
    quantity v_src across i_src through ground to node_top;
    -- Parallel resistor R1 = 10.0 ohms
    quantity v_r1 across i_r1 through node_top to ground;
    -- Parallel resistor R2 = 20.0 ohms
    quantity v_r2 across i_r2 through node_top to ground;
begin
    -- Current source
    i_src == 3.0;
    -- Resistor constitutive equations
    v_r1 == i_r1 * 10.0;
    v_r2 == i_r2 * 20.0;

    process
    begin
        wait for 10 fs;
        -- R_eq = 10 * 20 / 30 = 6.6667 ohms
        -- V_top = 3.0 * 6.6667 = 20.0 V
        assert abs(v_r1 - 20.0) < 0.05 report "FAIL: v_r1 mismatch" severity error;
        assert abs(v_r2 - 20.0) < 0.05 report "FAIL: v_r2 mismatch" severity error;
        -- I1 = 20 / 10 = 2.0 A, I2 = 20 / 20 = 1.0 A
        assert abs(i_r1 - 2.0) < 0.01 report "FAIL: i_r1 mismatch" severity error;
        assert abs(i_r2 - 1.0) < 0.01 report "FAIL: i_r2 mismatch" severity error;
        assert abs((i_r1 + i_r2) - 3.0) < 0.001 report "FAIL: KCL mismatch" severity error;

        report "PASSED: VHDL-AMS parallel current divider";
        wait;
    end process;
end architecture;
