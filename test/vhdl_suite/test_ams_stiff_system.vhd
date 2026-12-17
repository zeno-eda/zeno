-- test_ams_stiff_system.vhd
-- Stresses multi-rate stiff differential algebraic equation (DAE) system.
-- Ratio of fast-to-slow eigenvalues is 100:1 (tau_fast = 0.5 ns vs tau_slow = 50 ns).
-- Validates A-stable trapezoidal numerical integration without oscillation or divergence.

entity test_ams_stiff_system is
end entity;

architecture sim of test_ams_stiff_system is
    -- Input step drive
    signal u_in : real := 0.0;

    -- Continuous state quantities
    quantity x_fast : real := 0.0;
    quantity y_slow : real := 0.0;
    quantity z_coupled : real := 0.0;

    -- Fast rate: lambda = 5.0e9 s^-1 (tau = 0.2 ns)
    constant rate_fast : real := 5.0e9;
    -- Slow rate: lambda = 5.0e7 s^-1 (tau = 20 ns)
    constant rate_slow : real := 5.0e7;
    -- Intermediate rate: lambda = 2.5e8 s^-1 (tau = 4 ns)
    constant rate_mid : real := 2.5e8;
begin
    -- Fast boundary-layer state: tracks u_in rapidly
    x_fast'dot == -rate_fast * (x_fast - u_in);

    -- Slow state: driven by fast state x_fast
    y_slow'dot == -rate_slow * (y_slow - x_fast);

    -- Coupled intermediate state: driven by average of fast and slow
    z_coupled'dot == -rate_mid * (z_coupled - (x_fast + y_slow) * 0.5);

    process
    begin
        -- Step input from 0 to 10 V at t = 0
        wait for 0 fs;
        u_in <= 10.0;

        -- Check at t = 1.0 ns (5 * tau_fast, 0.05 * tau_slow):
        -- x_fast has fully relaxed: x_fast ~ 10.0 * (1 - e^-5) = 9.93 V
        -- y_slow has barely started: y_slow ~ 10.0 * (1 - e^-0.05) = 0.49 V
        wait for 1.0 ns;
        assert x_fast > 9.8 and x_fast < 10.05
            report "FAIL: fast state did not relax stably or exhibited overshoot" severity error;
        assert y_slow > 0.35 and y_slow < 0.65
            report "FAIL: slow state polluted by fast boundary layer" severity error;

        -- Check at t = 21.0 ns (1 * tau_slow):
        -- x_fast is steady at 10.0 V
        -- y_slow reaches ~63.2% of 10 V = 6.32 V
        wait for 20.0 ns;
        assert abs(x_fast - 10.0) < 0.05
            report "FAIL: fast state drifted away from target" severity error;
        assert abs(y_slow - 6.32) < 0.35
            report "FAIL: slow state 1-tau value mismatch" severity error;
        assert z_coupled > 7.0 and z_coupled < 9.0
            report "FAIL: coupled state mismatch at 21 ns" severity error;

        -- Check at t = 61.0 ns (~3 * tau_slow):
        -- y_slow reaches ~95% of 10 V = 9.5 V
        wait for 40.0 ns;
        assert abs(y_slow - 9.5) < 0.35
            report "FAIL: slow state 3-tau value mismatch" severity error;
        assert abs(z_coupled - 9.75) < 0.35
            report "FAIL: coupled state 3-tau value mismatch" severity error;

        report "PASSED: VHDL-AMS stiff multi-rate coupled DAE system";
        wait;
    end process;
end architecture;
