-- test_delta_cycles.vhd
-- Verifies zero-delay assignment schedules an event in the next delta cycle.
entity test_delta_cycles is
end entity;

architecture sim of test_delta_cycles is
    signal a : integer := 0;
begin
    process
    begin
        a <= 1; -- delta 1
        assert a = 0 report "FAILED: Delta cycle 0 update" severity error;
        wait for 0 fs; -- delta 2
        assert a = 1 report "FAILED: Delta cycle 1 update" severity error;
        report "PASSED: Delta cycle scheduling";
        wait;
    end process;
end architecture;
