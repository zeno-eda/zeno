-- test_ams_slew.vhd
entity test_ams_slew is
end entity;

architecture sim of test_ams_slew is
    quantity v_in : real := 0.0;
    quantity v_out : real := 0.0;
begin
    -- 10.0 V step at t = 0 ns
    v_in == 10.0;

    -- Slew rate limit of 1.0e8 V/s = 0.1 V/ns
    v_out == v_in'slew(1.0e8);

    process
    begin
        -- At t = 10 ns: v_out has ramped by 0.1 V/ns * 10 ns = 1.0 V
        wait for 10 ns;
        assert abs(v_out - 1.0) < 0.1 report "FAIL: slew output at 10ns mismatch" severity error;

        -- At t = 50 ns: v_out has ramped to 5.0 V
        wait for 40 ns;
        assert abs(v_out - 5.0) < 0.2 report "FAIL: slew output at 50ns mismatch" severity error;

        report "PASSED: VHDL-AMS slew attribute";
        wait;
    end process;
end architecture;
