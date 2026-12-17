-- test_ams_free_algebraic.vhd
entity test_ams_free_algebraic is
end entity;

architecture sim of test_ams_free_algebraic is
    quantity x : real := 0.0;
    quantity y : real := 0.0;
begin
    -- Coupled 2x2 linear algebraic equations:
    -- x + 2*y == 7.0
    -- 3*x - y == 7.0
    x + 2.0 * y == 7.0;
    3.0 * x - y == 7.0;

    process
    begin
        wait for 10 fs;
        -- Solution: x = 3.0, y = 2.0
        assert abs(x - 3.0) < 1.0e-4 report "FAIL: x mismatch" severity error;
        assert abs(y - 2.0) < 1.0e-4 report "FAIL: y mismatch" severity error;

        report "PASSED: VHDL-AMS free quantity algebraic solver";
        wait;
    end process;
end architecture;
