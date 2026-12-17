-- test_ams_rc_transient.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_rc_transient is
end entity;

architecture sim of test_ams_rc_transient is
    terminal p_in, node_mid : electrical;
    -- Step source: 10 V
    quantity v_in across i_in through p_in to ground;
    -- Resistor R = 1000 ohms
    quantity v_r across i_r through p_in to node_mid;
    -- Capacitor C = 10 pF (tau = R * C = 10 ns)
    quantity v_c across i_c through node_mid to ground;
begin
    -- 10V step
    v_in == 10.0;
    -- Resistor Ohm's law
    v_r == i_r * 1000.0;
    -- Capacitor ODE: i = C * dv/dt
    i_c == 10.0e-12 * v_c'dot;

    process
    begin
        -- At t = 0 ns, v_c = 0.0 V
        wait for 0 fs;
        assert abs(v_c) < 0.05 report "FAIL: initial v_c non-zero" severity error;

        -- At t = 10 ns (1 tau = 10 ns): v_c = 10 * (1 - e^-1) = 6.3212 V
        wait for 10 ns;
        assert abs(v_c - 6.3212) < 0.15 report "FAIL: v_c at 1tau mismatch" severity error;

        -- At t = 20 ns (2 tau): v_c = 10 * (1 - e^-2) = 8.6466 V
        wait for 10 ns;
        assert abs(v_c - 8.6466) < 0.15 report "FAIL: v_c at 2tau mismatch" severity error;

        -- At t = 50 ns (5 tau): v_c = 10 * (1 - e^-5) = 9.9326 V
        wait for 30 ns;
        assert abs(v_c - 9.9326) < 0.10 report "FAIL: v_c at 5tau mismatch" severity error;

        report "PASSED: VHDL-AMS RC step transient response";
        wait;
    end process;
end architecture;
