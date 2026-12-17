-- test_014a_access_to_protected_types.vhd
-- LCS-2016-014a: Access Types to Protected Types and Composites of Protected Types

entity test_014a_access_to_protected_types is
end entity;

architecture tb of test_014a_access_to_protected_types is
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

    type counter_ptr is access counter;
begin
    process is
        variable p : counter_ptr;
        variable val : integer;
    begin
        p := new counter;
        val := p.get_count;
        assert val = 0 report "FAIL: initial alloc" severity error;

        p.inc;
        val := p.get_count;
        assert val = 1 report "FAIL: count after inc" severity error;

        report "PASSED";
        wait;
    end process;
end architecture tb;
