entity test_subprograms_advanced is
end entity;

architecture sim of test_subprograms_advanced is
    -- Test procedure with out parameter
    procedure add_one(val : in integer; result : out integer) is
    begin
        wait for 0 fs;
        result := val + 1;
    end procedure;

    -- Test procedure with inout parameter
    procedure increment(val : inout integer) is
    begin
        wait for 0 fs;
        val := val + 1;
    end procedure;

    -- Test nested calls
    function square(n : integer) return integer is
    begin
        return n * n;
    end function;

    function sum_squares(a, b : integer) return integer is
    begin
        return square(a) + square(b);
    end function;

    signal sig1 : integer := 0;
    signal sig2 : integer := 0;

    -- Process 3: Tests interleaved subprogram calls with wait
    procedure slow_increment(val : in integer; signal res : out integer) is
    begin
        wait for 10 fs;
        res <= val + 1;
    end procedure;

begin
    -- Process 1: Tests out and inout parameters
    process
        variable v1 : integer := 10;
        variable v2 : integer := 0;
    begin
        add_one(v1, v2);
        assert v2 = 11 report "FAILED: add_one (out parameter)" severity error;

        v1 := 20;
        increment(v1);
        assert v1 = 21 report "FAILED: increment (inout parameter)" severity error;

        report "PASSED: Out and InOut parameters";
        wait;
    end process;

    -- Process 2: Tests nested calls and recursion interference
    process
        variable s : integer;
    begin
        s := sum_squares(3, 4);
        assert s = 25 report "FAILED: sum_squares (nested calls)" severity error;
        
        report "PASSED: Nested calls";
        wait;
    end process;

    -- Process 3: Test interleaved subprogram calls with wait
    process
    begin
        slow_increment(100, sig1);
        wait;
    end process;

    process
    begin
        wait for 5 fs;
        slow_increment(200, sig2);
        wait;
    end process;

    process
    begin
        wait for 20 fs;
        assert sig1 = 101 report "FAILED: interleaved slow_increment 1" severity error;
        assert sig2 = 201 report "FAILED: interleaved slow_increment 2" severity error;
        report "PASSED: Interleaved subprogram calls";
        wait;
    end process;

end architecture;
