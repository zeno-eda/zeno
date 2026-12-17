-- test_loops.vhd
entity test_loops is
end entity;

architecture sim of test_loops is
    signal for_sum : integer := 0;
    signal while_sum : integer := 0;
    signal exit_sum : integer := 0;
begin
    process
        variable temp : integer := 0;
        variable j : integer := 1;
    begin
        -- For loop
        temp := 0;
        for i in 1 to 5 loop
            temp := temp + i;
        end loop;
        for_sum <= temp;
        
        -- While loop
        temp := 0;
        j := 1;
        while j <= 5 loop
            temp := temp + j;
            j := j + 1;
        end loop;
        while_sum <= temp;
        
        -- Loop with exit
        temp := 0;
        j := 1;
        loop
            temp := temp + j;
            j := j + 1;
            exit when j > 5;
        end loop;
        exit_sum <= temp;
        
        wait for 1 fs;
        
        assert for_sum = 15 report "FAILED: For loop sum" severity error;
        assert while_sum = 15 report "FAILED: While loop sum" severity error;
        assert exit_sum = 15 report "FAILED: Exit loop sum" severity error;
        
        report "PASSED: Loop statements";
        wait;
    end process;
end architecture;
