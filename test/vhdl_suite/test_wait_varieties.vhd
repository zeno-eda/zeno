-- test_wait_varieties.vhd
entity test_wait_varieties is
end entity;

architecture sim of test_wait_varieties is
    signal s1, s2 : bit := '0';
    signal step : integer := 0;
begin
    -- Driver process
    process
    begin
        wait for 10 fs;
        s1 <= '1';
        wait for 10 fs;
        s2 <= '1';
        wait for 10 fs;
        s1 <= '0';
        s2 <= '0';
        wait;
    end process;
    
    -- Monitor process testing different waits
    process
    begin
        -- Wait for 10 fs (at time 0)
        wait for 10 fs;
        step <= 1;
        
        -- Wait on s2 (should wake at time 20 fs when s2 changes)
        wait on s2;
        step <= 2;
        
        -- Wait until s1 = '0' (should wake at time 30 fs)
        wait until s1 = '0';
        step <= 3;
        
        -- Wait for 5 fs OR s1 changes (timeout case, should wake at 35 fs)
        wait on s1 for 5 fs;
        step <= 4;
        
        wait for 1 fs;
        assert step = 4 report "FAILED: wait steps" severity error;
        
        report "PASSED: Wait varieties";
        wait;
    end process;
end architecture;
