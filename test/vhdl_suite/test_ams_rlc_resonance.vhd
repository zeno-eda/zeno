-- test_ams_rlc_resonance.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_rlc_resonance is
end entity;

architecture sim of test_ams_rlc_resonance is
    terminal p_in, node_1, node_2 : electrical;
    -- Step source: 10 V
    quantity v_in across i_in through p_in to ground;
    -- Resistor R = 20 ohms
    quantity v_r across i_r through p_in to node_1;
    -- Inductor L = 100 nH: v = L * di/dt
    quantity v_l across i_l through node_1 to node_2;
    -- Capacitor C = 10 pF: i = C * dv/dt
    quantity v_c across i_c through node_2 to ground;
begin
    -- 10V step
    v_in == 10.0;
    -- Resistor
    v_r == i_r * 20.0;
    -- Inductor
    v_l == 100.0e-9 * i_l'dot;
    -- Capacitor
    i_c == 10.0e-12 * v_c'dot;

    process
    begin
        wait for 0 fs;
        assert abs(v_c) < 0.1 report "FAIL: initial v_c non-zero" severity error;

        -- First overshoot peak at ~3.16 ns: V_c ~ 17.29 V
        wait for 3160 ps;
        assert abs(v_c - 17.29) < 1.0 report "FAIL: peak overshoot mismatch" severity error;

        -- Settled state at 50 ns: V_c ~ 10.0 V
        wait for 46840 ps; -- total 50 ns
        assert abs(v_c - 10.0) < 0.2 report "FAIL: steady state mismatch" severity error;

        report "PASSED: VHDL-AMS RLC resonance step response";
        wait;
    end process;
end architecture;
