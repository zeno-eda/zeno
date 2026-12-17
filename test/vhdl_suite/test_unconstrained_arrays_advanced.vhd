entity test_unconstrained_arrays_advanced is
end entity;

architecture sim of test_unconstrained_arrays_advanced is
    function sum_elements(arr : integer_vector) return integer is
        variable total : integer := 0;
    begin
        for i in arr'range loop
            total := total + arr(i);
        end loop;
        return total;
    end function;

    function get_length(arr : integer_vector) return integer is
    begin
        return arr'length;
    end function;

    -- Procedure with unconstrained out parameter
    procedure reverse_array(arr : in integer_vector; result : out integer_vector) is
        variable j : integer;
    begin
        j := result'left;
        for i in arr'reverse_range loop
            result(j) := arr(i);
            if result'ascending then
                j := j + 1;
            else
                j := j - 1;
            end if;
        end loop;
    end procedure;

begin
    process
        variable v1 : integer_vector(0 to 4) := (1, 2, 3, 4, 5);
        variable v2 : integer_vector(10 downto 8) := (10, 20, 30);
        variable v3 : integer_vector(0 to 2);
        variable v4 : integer_vector(2 downto 0);
        variable s : integer;
        variable l : integer;
    begin
        -- Test basic slices
        s := sum_elements(v1(1 to 3)); -- 2 + 3 + 4 = 9
        l := get_length(v1(1 to 3));   -- 3
        assert s = 9 report "FAILED: sum_elements(v1(1 to 3))" severity error;
        assert l = 3 report "FAILED: get_length(v1(1 to 3))" severity error;

        -- Test reverse slices
        s := sum_elements(v1(3 downto 1)); -- 4 + 3 + 2 = 9
        l := get_length(v1(3 downto 1));   -- 3
        assert s = 9 report "FAILED: sum_elements(v1(3 downto 1))" severity error;
        assert l = 3 report "FAILED: get_length(v1(3 downto 1))" severity error;

        -- Test procedure with unconstrained out parameter
        reverse_array(v1(0 to 2), v3); -- v1(0 to 2) is (1, 2, 3), so v3 should be (3, 2, 1)
        assert v3(0) = 3 and v3(1) = 2 and v3(2) = 1 report "FAILED: reverse_array (ascending)" severity error;

        reverse_array(v1(0 to 2), v4); -- v4 is (2 downto 0), so v4 should be (3, 2, 1)
        assert v4(2) = 3 and v4(1) = 2 and v4(0) = 1 report "FAILED: reverse_array (descending)" severity error;

        report "PASSED: Advanced unconstrained arrays";
        wait;
    end process;
end architecture;
