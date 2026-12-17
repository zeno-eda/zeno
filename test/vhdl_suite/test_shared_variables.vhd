-- test_shared_variables.vhd
-- Verifies shared variables are accessible from multiple processes.
-- Uses a synchronisation signal to sequence the processes deterministically.
entity test_shared_variables is
end entity;

architecture sim of test_shared_variables is
    shared variable shared_sum  : integer := 0;
    shared variable shared_flag : boolean := false;
    signal go   : boolean := false;
    signal done : boolean := false;
begin
    -- Producer process: accumulates into shared_sum
    producer : process
    begin
        wait until go;
        shared_sum := 10;
        shared_sum := shared_sum + 5;
        shared_flag := true;
        done <= true;
        wait;
    end process;

    -- Controller / checker process
    checker : process
    begin
        assert shared_sum = 0 report "FAIL: initial shared_sum" severity error;

        -- Kick the producer
        go <= true;
        wait until done;

        -- Now check the shared state written by the producer
        assert shared_sum  = 15   report "FAIL: shared_sum after producer" severity error;
        assert shared_flag = true  report "FAIL: shared_flag" severity error;

        -- Checker itself writes to the shared variable
        shared_sum := shared_sum * 2;
        assert shared_sum = 30 report "FAIL: shared_sum after checker write" severity error;

        report "PASSED: Shared variables";
        wait;
    end process;
end architecture;
