entity test_type_conversions is
end entity;

architecture sim of test_type_conversions is
    type custom_int_array is array (0 to 2) of integer;
    type another_int_array is array (0 to 2) of integer;

    signal s_custom : custom_int_array := (1, 2, 3);
    signal s_another : another_int_array;

begin
    process
        variable v_int : integer;
        variable v_real : real;
    begin
        -- Test 1: Real to Integer conversion
        v_int := integer(5.7);
        -- Note: in standard VHDL, conversion from real to integer rounds to the nearest integer.
        -- 5.7 rounds to 6.
        assert v_int = 6 report "FAILED: real to integer conversion got " & integer'image(v_int) severity error;

        -- Test 2: Integer to Real conversion
        v_real := real(42);
        assert v_real = 42.0 report "FAILED: integer to real conversion" severity error;

        -- Test 3: Type Qualification
        v_int := integer'(10);
        assert v_int = 10 report "FAILED: type qualification" severity error;

        -- Test 4: Closely related array type conversion
        s_another <= another_int_array(s_custom);
        wait for 1 fs;
        assert s_another(0) = 1 report "FAILED: array type conversion index 0" severity error;
        assert s_another(1) = 2 report "FAILED: array type conversion index 1" severity error;
        assert s_another(2) = 3 report "FAILED: array type conversion index 2" severity error;

        report "PASSED: Type Conversions";
        wait;
    end process;
end architecture;
