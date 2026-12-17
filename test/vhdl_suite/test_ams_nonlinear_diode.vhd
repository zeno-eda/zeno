-- test_ams_nonlinear_diode.vhd
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity test_ams_nonlinear_diode is
end entity;

architecture sim of test_ams_nonlinear_diode is
    terminal p_src, node_mid : electrical;
    -- Source voltage signal/quantity
    signal src_val : real := 5.0;
    quantity v_src across i_src through p_src to ground;
    -- Resistor R = 100.0 ohms
    quantity v_r across i_r through p_src to node_mid;
    -- Diode between node_mid and ground
    quantity v_d across i_d through node_mid to ground;
    -- Diode constants: Is = 1e-14 A, Vt = 0.026 V
    constant IS_CONST : real := 1.0e-14;
    constant VT_CONST : real := 0.026;
begin
    v_src == src_val;
    v_r == i_r * 100.0;
    -- Shockley diode equation: i = Is * (exp(v / Vt) - 1.0)
    i_d == IS_CONST * (exp(v_d / VT_CONST) - 1.0);

    process
    begin
        wait for 10 fs;
        -- Forward bias at 5V:
        -- v_d should settle around 0.73 V
        assert abs(v_d - 0.73) < 0.05 report "FAIL: forward diode voltage mismatch" severity error;
        -- i_d should settle around (5.0 - 0.73) / 100 = 0.0427 A
        assert abs(i_d - 0.0427) < 0.005 report "FAIL: forward diode current mismatch" severity error;

        -- Reverse bias at -5V
        src_val <= -5.0;
        wait for 10 fs;
        -- v_d should settle around -5.0 V
        assert abs(v_d - (-5.0)) < 0.05 report "FAIL: reverse diode voltage mismatch" severity error;
        -- i_d should be close to 0 (-Is)
        assert abs(i_d) < 1.0e-9 report "FAIL: reverse diode leakage mismatch" severity error;

        report "PASSED: VHDL-AMS non-linear diode Newton-Raphson solve";
        wait;
    end process;
end architecture;
