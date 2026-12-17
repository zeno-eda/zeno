-- test_ams_ramp_slew2.vhd
entity test_ams_ramp_slew2 is
end entity;

architecture sim of test_ams_ramp_slew2 is
    signal s_in : real := 0.0;
    quantity q_ramp : real := 0.0;
    quantity q_target : real := 0.0;
    quantity q_slew : real := 0.0;
begin
    -- Signal ramp with 20 ns rise time and 10 ns fall time
    q_ramp == s_in'ramp(20.0e-9, 10.0e-9);

    -- Quantity slew with asymmetric max rising slope (1e8 V/s) and falling slope (-2e8 V/s)
    q_slew == q_target'slew(1.0e8, -2.0e8);
    q_target == s_in;

    process
    begin
        wait for 0 fs;
        -- Step signal s_in from 0.0 to 10.0 at t = 0
        s_in <= 10.0;

        -- Halfway through 20 ns rise (at t = 10 ns): q_ramp = 5.0, q_slew = 1.0
        wait for 10 ns;
        assert abs(q_ramp - 5.0) < 0.25
            report "FAIL: s_in'ramp rising midpoint mismatch"
            severity error;
        assert abs(q_slew - 1.0) < 0.15
            report "FAIL: q_target'slew(rise, fall) rising mismatch"
            severity error;

        -- At t = 20 ns: q_ramp reaches 10.0
        wait for 10 ns;
        assert abs(q_ramp - 10.0) < 0.25
            report "FAIL: s_in'ramp full rise mismatch"
            severity error;

        report "PASSED: VHDL-AMS 'ramp and 2-arg 'slew attributes";
        wait;
    end process;
end architecture;
