-- test_014_composites_of_protected_types.vhd
-- LCS-2016-014: Composites of Protected Types

entity test_014_composites_of_protected_types is
end entity;

architecture tb of test_014_composites_of_protected_types is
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

    type counter_array is array (1 to 2) of counter;

    type counter_rec is record
        c : counter;
        val : integer;
    end record;
begin
    process is
        variable arr : counter_array;
        variable rec : counter_rec;
        variable val : integer;
    begin
        -- Array tests
        val := arr(1).get_count;
        assert val = 0 report "FAIL: initial array element count" severity error;

        arr(1).inc;
        val := arr(1).get_count;
        assert val = 1 report "FAIL: array element count after inc" severity error;

        val := arr(2).get_count;
        assert val = 0 report "FAIL: other array element changed" severity error;

        -- Record tests
        val := rec.c.get_count;
        assert val = 0 report "FAIL: initial record element count" severity error;

        rec.c.inc;
        val := rec.c.get_count;
        assert val = 1 report "FAIL: record element count after inc" severity error;

        report "PASSED";
        wait;
    end process;
end architecture tb;
