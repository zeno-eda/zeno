-- test_ams_tolerance.vhd
entity test_ams_tolerance is
end entity;

architecture sim of test_ams_tolerance is
    quantity v : real := 0.0;
    quantity i : real := 0.0;
begin
    i == 2.0;

    -- Simultaneous equation with explicit tolerance clause
    v == i * 100.0 tolerance 1.0e-4;

    process
    begin
        wait for 10 fs;
        assert abs(v - 200.0) < 0.1 report "FAIL: v mismatch" severity error;

        report "PASSED: VHDL-AMS simultaneous equation tolerance";
        wait;
    end process;
end architecture;
