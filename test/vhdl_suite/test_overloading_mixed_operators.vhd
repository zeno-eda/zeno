entity test_overloading_mixed_operators is
end entity;

architecture sim of test_overloading_mixed_operators is
    type vector3 is record
        x : real;
        y : real;
        z : real;
    end record;

    -- Overload binary "+" for vector3
    function "+"(l, r : vector3) return vector3 is
    begin
        return (x => l.x + r.x, y => l.y + r.y, z => l.z + r.z);
    end function;

    -- Overload binary "*" for vector3 * real (scalar multiplication)
    function "*"(v : vector3; s : real) return vector3 is
    begin
        return (x => v.x * s, y => v.y * s, z => v.z * s);
    end function;

    -- Overload binary "*" for vector3 * vector3 (dot product returning real)
    function "*"(l, r : vector3) return real is
    begin
        return l.x * r.x + l.y * r.y + l.z * r.z;
    end function;

begin
    process
        variable v1 : vector3 := (x => 1.0, y => 2.0, z => 3.0);
        variable v2 : vector3 := (x => 4.0, y => 5.0, z => 6.0);
        variable v3 : vector3;
        variable dot : real;
        variable combined : real;
    begin
        -- Test 1: Vector addition
        v3 := v1 + v2;
        assert v3.x = 5.0 report "FAILED: vector addition x" severity error;
        assert v3.y = 7.0 report "FAILED: vector addition y" severity error;
        assert v3.z = 9.0 report "FAILED: vector addition z" severity error;

        -- Test 2: Scalar multiplication
        v3 := v1 * 2.0;
        assert v3.x = 2.0 report "FAILED: scalar multiplication x" severity error;
        assert v3.y = 4.0 report "FAILED: scalar multiplication y" severity error;
        assert v3.z = 6.0 report "FAILED: scalar multiplication z" severity error;

        -- Test 3: Dot product
        dot := v1 * v2;
        assert dot = 32.0 report "FAILED: dot product" severity error;

        -- Test 4: Mixed complex expression
        -- v1 * v2 returns real, so (v1 * v2) + 10.0 should use real "+" operator
        combined := (v1 * v2) + 10.0;
        assert combined = 42.0 report "FAILED: mixed operators expression" severity error;

        report "PASSED: Mixed Operators Overloading";
        wait;
    end process;
end architecture;
