entity test_overloading_defaults is
end entity;

architecture sim of test_overloading_defaults is
    -- Overloading by parameter names
    procedure print_val(val_i : in integer) is
    begin
        report "VAL_I: " & integer'image(val_i);
    end procedure;

    procedure print_val(val_r : in real) is
    begin
        report "VAL_R: " & real'image(val_r);
    end procedure;

    -- Overloading with default parameter values
    function calc(x : integer; y : integer := 5) return integer is
    begin
        return x + y;
    end function;

    function calc(x : integer) return real is
    begin
        return real(x) + 0.1;
    end function;

begin
    process
        variable v_int : integer;
        variable v_real : real;
    begin
        -- Test 1: Resolve by named parameters
        -- Since the actual names match, they should resolve to the corresponding overloads
        print_val(val_i => 42);
        print_val(val_r => 3.14);

        -- Test 2: Resolve by context return type when default is present
        -- calc(x => 10) can match both, but LHS is integer so it must resolve to calc(integer, integer) return integer
        v_int := calc(x => 10);
        assert v_int = 15 report "FAILED: calc(integer) with default" severity error;

        -- calc(x => 10) can match both, but LHS is real so it must resolve to calc(integer) return real
        v_real := calc(x => 10);
        assert v_real = 10.1 report "FAILED: calc(integer) return real" severity error;

        -- Test 3: Providing the optional parameter resolves to the integer version
        v_int := calc(x => 10, y => 20);
        assert v_int = 30 report "FAILED: calc(integer, integer)" severity error;

        report "PASSED: Overloading Defaults and Names";
        wait;
    end process;
end architecture;
