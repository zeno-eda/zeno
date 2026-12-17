-- test_ams_free_ode.vhd
entity test_ams_free_ode is
end entity;

architecture sim of test_ams_free_ode is
    -- Initial condition q = 10.0
    quantity q : real := 10.0;
begin
    -- ODE: dq/dt + 1e8 * q == 0 (tau = 10 ns)
    q'dot + 1.0e8 * q == 0.0;

    process
    begin
        -- At t = 0 ns: q = 10.0
        wait for 0 fs;
        assert abs(q - 10.0) < 0.05 report "FAIL: initial q mismatch" severity error;

        -- At t = 10 ns (1 tau): q = 10.0 * e^-1 = 3.6788
        wait for 10 ns;
        assert abs(q - 3.6788) < 0.10 report "FAIL: q at 1tau mismatch" severity error;

        -- At t = 20 ns (2 tau): q = 10.0 * e^-2 = 1.3534
        wait for 10 ns;
        assert abs(q - 1.3534) < 0.08 report "FAIL: q at 2tau mismatch" severity error;

        report "PASSED: VHDL-AMS free ODE decay";
        wait;
    end process;
end architecture;
