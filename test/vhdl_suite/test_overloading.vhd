entity test_overloading is
end entity;

architecture sim of test_overloading is
    -- Overloading by parameter count
    procedure log_msg(msg : string) is
    begin
        report "MSG: " & msg;
    end procedure;

    procedure log_msg(msg : string; val : integer) is
    begin
        report "MSG: " & msg & " VAL: " & integer'image(val);
    end procedure;

    -- Overloading by parameter type
    function double_it(n : integer) return integer is
    begin
        return n * 2;
    end function;

    function double_it(n : real) return real is
    begin
        return n * 2.0;
    end function;

    -- Overloading by return type (tricky in VHDL)
    function get_val return integer is
    begin
        return 42;
    end function;

    function get_val return real is
    begin
        return 3.14;
    end function;

    signal res_int : integer;
    signal res_real : real;

begin
    process
        variable v_int : integer;
        variable v_real : real;
    begin
        -- Test parameter count overloading
        log_msg("Hello");
        log_msg("Number", 123);

        -- Test parameter type overloading
        v_int := double_it(10);
        assert v_int = 20 report "FAILED: double_it(integer)" severity error;

        v_real := double_it(5.0);
        assert v_real = 10.0 report "FAILED: double_it(real)" severity error;

        -- Test return type overloading
        v_int := get_val;
        assert v_int = 42 report "FAILED: get_val (integer)" severity error;

        v_real := get_val;
        assert v_real = 3.14 report "FAILED: get_val (real)" severity error;

        report "PASSED: Subprogram Overloading";
        wait;
    end process;
end architecture;
