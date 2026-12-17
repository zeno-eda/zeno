-- test_ams_laplace_ztf.vhd
entity test_ams_laplace_ztf is
end entity;

architecture sim of test_ams_laplace_ztf is
    quantity v_in : real := 0.0;
    quantity v_lp : real := 0.0;
    quantity v_z : real := 0.0;
begin
    v_in == 5.0;

    -- Continuous Laplace transfer function filter
    v_lp == v_in'ltf(1.0);

    -- Discrete Z-transform transfer function filter
    v_z == v_in'ztf(1.0);

    process
    begin
        wait for 10 fs;
        assert abs(v_lp - 5.0) < 0.1 report "FAIL: laplace filter output mismatch" severity error;
        assert abs(v_z - 5.0) < 0.1 report "FAIL: ztransform filter output mismatch" severity error;

        report "PASSED: VHDL-AMS laplace and ztransform filter attributes";
        wait;
    end process;
end architecture;
