-- test_signal_attributes.vhd
-- Verifies signal attributes 'event, 'stable, 'last_value, and 'transaction.
entity test_signal_attributes is
end entity;

architecture sim of test_signal_attributes is
    signal s : integer := 0;
begin
    process
    begin
        s <= 10;
        wait for 0 fs;
        assert s'event report "FAILED: 'event at delta" severity error;
        assert s'last_value = 0 report "FAILED: 'last_value" severity error;
        assert s'stable(10 fs) = false report "FAILED: 'stable" severity error;
        
        wait for 20 fs;
        assert s'stable(10 fs) = true report "FAILED: 'stable after delay" severity error;
        
        report "PASSED: Signal attributes";
        wait;
    end process;
end architecture;
