-- test_ams_above.vhd
entity test_ams_above is
end entity;

architecture sim of test_ams_above is
    quantity q : real;
    signal trig_low : boolean;
    signal trig_high : boolean;
begin
    -- Since q defaults to 0.0:
    -- q'above(1.0) -> 0.0 > 1.0 -> false
    trig_low <= q'above(1.0);
    
    -- q'above(-1.0) -> 0.0 > -1.0 -> true
    trig_high <= q'above(-1.0);

    process
    begin
        wait for 10 fs;
        assert not trig_low report "FAIL: trig_low should be false" severity error;
        assert trig_high report "FAIL: trig_high should be true" severity error;

        report "PASSED: VHDL-AMS above attribute";
        wait;
    end process;
end architecture;
