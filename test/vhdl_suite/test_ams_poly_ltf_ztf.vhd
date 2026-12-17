-- test_ams_poly_ltf_ztf.vhd
entity test_ams_poly_ltf_ztf is
end entity;

architecture sim of test_ams_poly_ltf_ztf is
    -- First-order low-pass filter H(s) = 1 / (1 + tau * s) with tau = 10 ns (1.0e-8 s)
    constant num_s : real_vector(0 to 0) := (0 => 1.0);
    constant den_s : real_vector(0 to 1) := (0 => 1.0, 1 => 1.0e-8);

    -- Discrete-time moving average filter H(z) = 0.5 + 0.5 * z^-1 with T = 5 ns
    constant num_z : real_vector(0 to 1) := (0 => 0.5, 1 => 0.5);
    constant den_z : real_vector(0 to 0) := (0 => 1.0);

    quantity v_in : real := 0.0;
    quantity v_ltf : real := 0.0;
    quantity v_ztf : real := 0.0;
begin
    v_in == 10.0;
    v_ltf == v_in'ltf(num_s, den_s);
    v_ztf == v_in'ztf(num_z, den_z, 5 ns);

    process
    begin
        -- At t = 10 ns (1 tau): v_ltf = 10 * (1 - e^-1) = 6.3212 V
        -- And after two 5 ns sample periods (t = 0 and t = 5 ns), v_ztf = 0.5*10 + 0.5*10 = 10.0 V
        wait for 10 ns;
        assert abs(v_ltf - 6.3212) < 0.25
            report "FAIL: polynomial 'ltf(num, den) at 1tau mismatch"
            severity error;
        assert abs(v_ztf - 10.0) < 0.1
            report "FAIL: polynomial 'ztf(num, den, T) steady-state mismatch"
            severity error;

        report "PASSED: VHDL-AMS polynomial 'ltf and 'ztf transfer functions";
        wait;
    end process;
end architecture;
