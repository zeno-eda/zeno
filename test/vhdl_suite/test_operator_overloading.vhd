entity test_operator_overloading is
end entity;

architecture sim of test_operator_overloading is
    type complex is record
        re : real;
        im : real;
    end record;

    -- Overload "+" for complex
    function "+"(l, r : complex) return complex is
    begin
        return (re => l.re + r.re, im => l.im + r.im);
    end function;

    -- Overload "-" for complex (unary)
    function "-"(v : complex) return complex is
    begin
        return (re => -v.re, im => -v.im);
    end function;

    -- Overload "*" for integer_vector (element-wise multiplication just for testing)
    function "*"(l, r : integer_vector) return integer_vector is
        variable res : integer_vector(l'range);
    begin
        for i in l'range loop
            res(i) := l(i) * r(i);
        end loop;
        return res;
    end function;

begin
    process
        variable c1 : complex := (re => 1.0, im => 2.0);
        variable c2 : complex := (re => 3.0, im => 4.0);
        variable c3 : complex;

        variable v1 : integer_vector(0 to 2) := (1, 2, 3);
        variable v2 : integer_vector(0 to 2) := (10, 20, 30);
        variable v3 : integer_vector(0 to 2);
    begin
        -- Binary complex addition
        c3 := c1 + c2;
        assert c3.re = 4.0 report "FAIL complex re" severity error;
        assert c3.im = 6.0 report "FAIL complex im" severity error;

        -- Unary complex negation
        c3 := -c1;
        assert c3.re = -1.0 report "FAIL complex neg re" severity error;
        assert c3.im = -2.0 report "FAIL complex neg im" severity error;

        -- Binary vector multiplication (overloaded)
        v3 := v1 * v2;
        assert v3(0) = 10 report "FAIL vector 0" severity error;
        assert v3(1) = 40 report "FAIL vector 1" severity error;
        assert v3(2) = 90 report "FAIL vector 2" severity error;

        report "PASSED: Operator Overloading";
        wait;
    end process;
end architecture;
