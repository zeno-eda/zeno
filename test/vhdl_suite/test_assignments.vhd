entity test_assignments is
end entity;

architecture test of test_assignments is
    signal s1 : integer := 0;
begin
    process
        variable v1 : integer := 0;
    begin
        -- Variable assignment is immediate
        v1 := 10;
        assert v1 = 10 report "Variable assignment failed" severity failure;
        
        -- Signal assignment is scheduled
        s1 <= 20;
        assert s1 = 0 report "Signal should not update immediately" severity failure;
        
        -- Wait for 1 delta cycle (or 1 ps, but run_tests.sh runs up to 1ns)
        wait for 1 ps;
        
        -- Signal should be updated now
        assert s1 = 20 report "Signal assignment failed after wait" severity failure;
        
        report "PASSED";
        wait;
    end process;
end architecture;