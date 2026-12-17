-- test_ams_higher_order_dot.vhd
entity test_ams_higher_order_dot is
end entity;

architecture sim of test_ams_higher_order_dot is
    -- Second-order harmonic oscillator: x'' + omega^2 * x == 0
    -- With omega = 1.0e8 rad/s, x(0) = 1.0, x'(0) = 0.0 -> x(t) = cos(1.0e8 * t)
    quantity x : real := 1.0;
begin
    x'dot'dot + 1.0e16 * x == 0.0;

    process
    begin
        wait for 0 fs;
        assert abs(x - 1.0) < 0.05
            report "FAIL: initial x(0) mismatch"
            severity error;

        -- At t = 10 ns (1 radian): cos(1.0) = 0.5403
        wait for 10 ns;
        assert abs(x - 0.5403) < 0.08
            report "FAIL: x(10 ns) cos(1) mismatch"
            severity error;

        -- At t = 20 ns (2 radians): cos(2.0) = -0.4161
        wait for 10 ns;
        assert abs(x - (-0.4161)) < 0.10
            report "FAIL: x(20 ns) cos(2) mismatch"
            severity error;

        report "PASSED: VHDL-AMS higher-order chained 'dot'dot ODE";
        wait;
    end process;
end architecture;
