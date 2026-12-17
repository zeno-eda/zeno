entity test_control_flow is
end entity;

architecture test of test_control_flow is
begin
    process
        variable count : integer := 0;
        variable val : integer := 2;
    begin
        -- 1. If/elsif/else
        if val = 1 then
            assert false report "If logic failed" severity failure;
        elsif val = 2 then
            count := 1;
        else
            assert false report "Else logic failed" severity failure;
        end if;
        assert count = 1 report "If/elsif failed to execute correct branch" severity failure;

        -- 2. Case statement
        case count is
            when 0 => 
                assert false report "Case 0 failed" severity failure;
            when 1 => 
                count := 2;
            when others => 
                assert false report "Case others failed" severity failure;
        end case;
        assert count = 2 report "Case execution failed" severity failure;

        -- 3. For loop
        for i in 1 to 5 loop
            count := count + 1;
        end loop;
        assert count = 7 report "For loop execution failed" severity failure;

        -- 4. While loop
        while count < 10 loop
            count := count + 1;
        end loop;
        assert count = 10 report "While loop execution failed" severity failure;

        report "PASSED";
        wait;
    end process;
end architecture;