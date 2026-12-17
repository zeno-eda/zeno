-- test_protected_types.vhd
entity test_protected_types is
end entity;

architecture sim of test_protected_types is
    type counter is protected
        procedure inc;
        function get_count return integer;
    end protected counter;

    type counter is protected body
        variable count : integer := 0;
        procedure inc is
        begin
            count := count + 1;
        end procedure;
        function get_count return integer is
        begin
            return count;
        end function;
    end protected body counter;

    shared variable my_counter : counter;
begin
    process
        variable val : integer;
    begin
        val := my_counter.get_count;
        assert val = 0 report "FAIL: initial count" severity error;

        my_counter.inc;
        val := my_counter.get_count;
        assert val = 1 report "FAIL: count after inc" severity error;

        my_counter.inc;
        my_counter.inc;
        val := my_counter.get_count;
        assert val = 3 report "FAIL: count after more incs" severity error;

        report "PASSED: Protected Types";
        wait;
    end process;
end architecture;
