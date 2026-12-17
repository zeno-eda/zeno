-- test_ams_break_discontinuity.vhd
entity test_ams_break_discontinuity is
end entity;

architecture sim of test_ams_break_discontinuity is
    quantity q : real := 0.0;
begin
    -- First order decay: dq/dt + 1e8 * q == 0
    q'dot + 1.0e8 * q == 0.0;

    process
    begin
        wait for 10 ns;
        -- Apply a discontinuous jump at t = 10 ns
        break q => 8.0;

        wait for 10 fs;
        -- Immediate state check after break
        assert abs(q - 8.0) < 0.1
            report "FAIL: break value not applied"
            severity error;

        -- At t = 20 ns (10 ns after break): decay from 8.0 to 8.0 * e^-1 = 2.943
        wait for 9999990 fs; -- total 20 ns
        assert abs(q - 2.943) < 0.15
            report "FAIL: post-break decay mismatch"
            severity error;

        report "PASSED: VHDL-AMS break discontinuity handling";
        wait;
    end process;
end architecture;
