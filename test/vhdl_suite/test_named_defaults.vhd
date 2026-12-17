entity test_named_defaults is
end entity;

architecture sim of test_named_defaults is
    procedure check_vals(a : integer := 10; b : integer := 20; c : out integer) is
    begin
        c := a + b;
    end procedure;

    function add_three(x : integer := 1; y : integer := 2; z : integer := 3) return integer is
    begin
        return x + y + z;
    end function;
begin
    process
        variable v : integer;
        variable s : integer;
    begin
        -- 1. Positional with all arguments
        check_vals(1, 2, v);
        assert v = 3 report "FAIL 1" severity error;

        -- 2. Positional with missing arguments (using defaults)
        s := add_three(10, 20); -- z should be 3, sum = 33
        assert s = 33 report "FAIL 2" severity error;

        s := add_three(10); -- y=2, z=3, sum = 15
        assert s = 15 report "FAIL 3" severity error;

        s := add_three; -- x=1, y=2, z=3, sum = 6
        assert s = 6 report "FAIL 4" severity error;

        -- 3. Named association
        check_vals(c => v, a => 5, b => 6);
        assert v = 11 report "FAIL 5" severity error;

        -- 4. Named association with defaults
        check_vals(c => v, a => 100); -- b should be 20, sum = 120
        assert v = 120 report "FAIL 6" severity error;

        s := add_three(z => 100, x => 50); -- y should be 2, sum = 152
        assert s = 152 report "FAIL 7" severity error;

        report "PASSED: Named association and default values";
        wait;
    end process;
end architecture;
