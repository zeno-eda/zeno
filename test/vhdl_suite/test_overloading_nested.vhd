entity test_overloading_nested is
end entity;

architecture sim of test_overloading_nested is
    -- Nested overloading return type resolution
    function source_val return integer is
    begin
        return 10;
    end function;

    function source_val return real is
    begin
        return 20.5;
    end function;

    function process_val(x : integer) return integer is
    begin
        return x + 5;
    end function;

    function process_val(x : real) return real is
    begin
        return x + 10.0;
    end function;

    -- Deeply nested call
    function process_val(x : integer) return real is
    begin
        return real(x) + 0.5;
    end function;

begin
    process
        variable v_int : integer;
        variable v_real : real;
    begin
        -- The expected type of the assignment is integer.
        -- Therefore, process_val must return integer.
        -- The candidate is process_val(integer) return integer.
        -- Therefore, source_val must return integer.
        v_int := process_val(source_val);
        assert v_int = 15 report "FAILED: nested overload resolution (integer)" severity error;

        -- The expected type of the assignment is real.
        -- There are two candidates for process_val returning real:
        -- 1) process_val(real) return real
        -- 2) process_val(integer) return real
        -- In VHDL, this can be ambiguous unless we resolve which one to choose.
        -- However, let's see how our simulator handles it.
        v_real := process_val(20.5); -- process_val(real) return real
        assert v_real = 30.5 report "FAILED: process_val(real)" severity error;

        report "PASSED: Nested Overloading Resolution";
        wait;
      end process;
end architecture;
