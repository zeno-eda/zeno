-- test_ams_limit.vhd
entity test_ams_limit is
end entity;

architecture sim of test_ams_limit is
    quantity v : real := 0.0;
begin
    -- Ramp: dv/dt = 1e8 V/s
    v'dot == 1.0e8;

    -- Limit step size on v to at most 1.0 V per integration step
    limit v with 1.0;

    process
    begin
        wait for 10 ns;
        assert abs(v - 1.0) < 0.1 report "FAIL: v mismatch" severity error;

        report "PASSED: VHDL-AMS simultaneous limit statement";
        wait;
    end process;
end architecture;
