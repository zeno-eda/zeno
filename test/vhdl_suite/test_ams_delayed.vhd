-- test_ams_delayed.vhd
entity test_ams_delayed is
end entity;

architecture sim of test_ams_delayed is
    quantity v_in : real := 0.0;
    quantity v_out : real := 0.0;
begin
    -- Input is a continuous ramp: dv_in/dt = 1e8 V/s (0.1 V/ns)
    v_in'dot == 1.0e8;

    -- Output is delayed by 10 ns: v_out(t) == v_in(t - 10 ns)
    v_out == v_in'delayed(10 ns);

    process
    begin
        -- At t = 5 ns: v_in = 0.5 V, v_out = 0.0 V (before delay)
        wait for 5 ns;
        assert abs(v_in - 0.5) < 0.05 report "FAIL: v_in at 5ns mismatch" severity error;
        assert abs(v_out - 0.0) < 0.05 report "FAIL: v_out at 5ns mismatch" severity error;

        -- At t = 15 ns: v_in = 1.5 V, v_out = v_in(5ns) = 0.5 V
        wait for 10 ns;
        assert abs(v_in - 1.5) < 0.05 report "FAIL: v_in at 15ns mismatch" severity error;
        assert abs(v_out - 0.5) < 0.05 report "FAIL: v_out at 15ns mismatch" severity error;

        report "PASSED: VHDL-AMS delayed attribute";
        wait;
    end process;
end architecture;
