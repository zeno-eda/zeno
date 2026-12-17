-- test_ams_above_event.vhd
entity test_ams_above_event is
end entity;

architecture sim of test_ams_above_event is
    quantity v : real := 0.0;
    signal comp_out : boolean;
begin
    -- Ramp: dv/dt = 1e8 V/s = 0.1 V/ns (starts at 0.0 V)
    v'dot == 1.0e8;

    -- At threshold 2.5 V, event occurs when v crosses 2.5 V
    -- Time = 2.5 / 0.1 = 25.0 ns
    comp_out <= v'above(2.5);

    process
    begin
        -- Wait for comparator to transition to true
        wait until comp_out;

        -- At crossing, time should be ~25 ns
        assert now >= 24900 ps and now <= 25100 ps
            report "FAIL: comp_out event at wrong time"
            severity error;
        assert abs(v - 2.5) < 0.1
            report "FAIL: v at crossing mismatch"
            severity error;

        report "PASSED: VHDL-AMS above attribute threshold event";
        wait;
    end process;
end architecture;
