-- test_ams_conc_break.vhd
entity test_ams_conc_break is
end entity;

architecture sim of test_ams_conc_break is
    quantity q : real := 0.0;
    signal trig : boolean := false;
begin
    -- ODE: dq/dt + 1e8 * q == 0
    q'dot + 1.0e8 * q == 0.0;

    -- Concurrent break statement triggered on signal 'trig'
    break q => 12.0 on trig when trig = true;

    process
    begin
        wait for 10 ns;
        -- Trigger concurrent break via signal assignment
        trig <= true;
        wait for 10 fs;

        assert abs(q - 12.0) < 0.1
            report "FAIL: concurrent break value not applied"
            severity error;

        report "PASSED: VHDL-AMS concurrent break statement";
        wait;
    end process;
end architecture;
