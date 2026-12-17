-- test_access_types.vhd
-- Verifies access types: allocation, dereference read, dereference write.
entity test_access_types is
end entity;

architecture sim of test_access_types is
    type int_ptr is access integer;
    type real_ptr is access real;
begin
    process
        variable p  : int_ptr;
        variable q  : int_ptr;
        variable r  : real_ptr;
    begin
        -- Basic allocation and dereference
        p := new integer'(42);
        assert p.all = 42 report "FAIL: initial alloc" severity error;

        -- Dereference write
        p.all := 99;
        assert p.all = 99 report "FAIL: write through pointer" severity error;

        -- Two independent allocations
        q := new integer'(7);
        assert q.all = 7   report "FAIL: second alloc" severity error;
        assert p.all = 99  report "FAIL: first alloc unchanged" severity error;

        -- Real pointer
        r := new real'(3.14);
        assert r.all > 3.0  report "FAIL: real pointer low"  severity error;
        assert r.all < 3.2  report "FAIL: real pointer high" severity error;

        -- Mutate via pointer
        p.all := p.all + q.all;
        assert p.all = 106 report "FAIL: accumulate via pointers" severity error;

        report "PASSED: Access types";
        wait;
    end process;
end architecture;
