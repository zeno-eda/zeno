-- test_ams_integ.vhd
entity test_ams_integ is
end entity;

architecture sim of test_ams_integ is
    -- Constant rate input
    quantity q_rate : real := 2.0;
    -- Integrated quantity: q_accum = integral(q_rate dt)
    quantity q_accum : real := 0.0;
begin
    q_rate == 2.0;
    q_accum == q_rate'integ;

    process
    begin
        -- At t = 0: integral is 0.0
        wait for 0 fs;
        assert abs(q_accum) < 0.01 report "FAIL: initial integral non-zero" severity error;

        -- At t = 10 ns: integral of 2.0 * 10 ns = 20.0e-9
        wait for 10 ns;
        assert abs(q_accum - 20.0e-9) < 1.0e-10 report "FAIL: integral at 10ns mismatch" severity error;

        report "PASSED: VHDL-AMS integral attribute";
        wait;
    end process;
end architecture;
