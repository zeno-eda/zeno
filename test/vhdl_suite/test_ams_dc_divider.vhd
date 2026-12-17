-- test_ams_dc_divider.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_dc_divider is
end entity;

architecture sim of test_ams_dc_divider is
    terminal p_src, node_mid : electrical;
    -- Branch quantities
    -- Voltage source between p_src and ground
    quantity v_src across i_src through p_src to ground;
    -- Resistor R1 (4k) between p_src and node_mid
    quantity v_r1 across i_r1 through p_src to node_mid;
    -- Resistor R2 (6k) between node_mid and ground
    quantity v_r2 across i_r2 through node_mid to ground;
begin
    -- Source constraint: 10V
    v_src == 10.0;
    -- Ohm's law for R1 and R2
    v_r1 == i_r1 * 4000.0;
    v_r2 == i_r2 * 6000.0;

    process
    begin
        wait for 10 fs;
        -- DC operating point checks:
        -- v_r2 should be 6.0 V
        assert abs(v_r2 - 6.0) < 0.01 report "FAIL: v_r2 mismatch" severity error;
        -- v_r1 should be 4.0 V
        assert abs(v_r1 - 4.0) < 0.01 report "FAIL: v_r1 mismatch" severity error;
        -- Current should be 1.0 mA
        assert abs(i_r1 - 1.0e-3) < 1.0e-5 report "FAIL: i_r1 mismatch" severity error;
        assert abs(i_r2 - 1.0e-3) < 1.0e-5 report "FAIL: i_r2 mismatch" severity error;

        report "PASSED: VHDL-AMS DC voltage divider";
        wait;
    end process;
end architecture;
