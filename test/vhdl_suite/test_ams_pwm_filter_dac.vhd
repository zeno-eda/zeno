-- test_ams_pwm_filter_dac.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_pwm_filter_dac is
end entity;

architecture sim of test_ams_pwm_filter_dac is
    terminal p_pwm, node_out : electrical;
    -- Digital PWM voltage level: 0.0 or 5.0 V
    signal pwm_bit : bit := '0';
    signal pwm_volt : real := 0.0;
    -- Branch quantities
    quantity v_pwm across i_pwm through p_pwm to ground;
    quantity v_r across i_r through p_pwm to node_out;
    quantity v_c across i_c through node_out to ground;
    -- Comparator threshold output
    signal threshold_reached : boolean;
begin
    -- Drive analog source from digital PWM level
    pwm_volt <= 5.0 when pwm_bit = '1' else 0.0;
    v_pwm == pwm_volt;

    -- RC filter: R = 1000 ohms, C = 10 pF (tau = 10 ns)
    v_r == i_r * 1000.0;
    i_c == 10.0e-12 * v_c'dot;

    -- Analog-to-digital comparator: v_c > 2.0 V
    threshold_reached <= v_c'above(2.0);

    -- 50 MHz digital PWM generator (period 20 ns: 10 ns high, 10 ns low)
    process
    begin
        for k in 1 to 4 loop
            pwm_bit <= '1';
            wait for 10 ns;
            pwm_bit <= '0';
            wait for 10 ns;
        end loop;
        wait;
    end process;

    -- Verification process
    process
    begin
        -- At t = 0, v_c = 0.0 V
        wait for 1 fs;
        assert abs(v_c) < 0.05 report "FAIL: initial filter output non-zero" severity error;

        -- After 70 ns (3.5 cycles of PWM), average capacitor voltage should rise above 2.0 V
        wait for 70 ns;
        assert threshold_reached report "FAIL: analog comparator did not trigger" severity error;
        assert abs(v_c - 2.5) < 1.25 report "FAIL: filter voltage out of ripple band" severity error;

        report "PASSED: VHDL-AMS PWM filter mixed-signal loop";
        wait;
    end process;
end architecture;
