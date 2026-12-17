-- test_multidim_arrays.vhd
-- Verifies 2-D arrays: element read/write, row sum, and transpose-like copy.
entity test_multidim_arrays is
end entity;

architecture sim of test_multidim_arrays is
    type matrix is array (0 to 1, 0 to 2) of integer;
    signal m : matrix := ((1, 2, 3), (4, 5, 6));
begin
    process
        variable sum_row0 : integer;
        variable sum_row1 : integer;
        variable tmp      : matrix;
    begin
        -- Verify initial values
        assert m(0, 0) = 1 report "FAIL: m(0,0)" severity error;
        assert m(0, 1) = 2 report "FAIL: m(0,1)" severity error;
        assert m(0, 2) = 3 report "FAIL: m(0,2)" severity error;
        assert m(1, 0) = 4 report "FAIL: m(1,0)" severity error;
        assert m(1, 2) = 6 report "FAIL: m(1,2)" severity error;

        -- Row sums
        sum_row0 := m(0,0) + m(0,1) + m(0,2);
        sum_row1 := m(1,0) + m(1,1) + m(1,2);
        assert sum_row0 = 6  report "FAIL: row 0 sum" severity error;
        assert sum_row1 = 15 report "FAIL: row 1 sum" severity error;

        -- Write then re-read
        m(0, 0) <= 99;
        wait for 0 fs;
        assert m(0, 0) = 99 report "FAIL: element write" severity error;
        assert m(0, 1) = 2  report "FAIL: neighbour unchanged" severity error;

        -- Variable 2-D copy
        tmp := ((10, 20, 30), (40, 50, 60));
        assert tmp(1, 1) = 50 report "FAIL: var matrix element" severity error;

        report "PASSED: Multidimensional arrays";
        wait;
    end process;
end architecture;
