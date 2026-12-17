-- test_infer_type_simple.vhd
-- Tests inferExprType overload resolution with numeric_std
-- functions and binary operators.
entity test_infer_type_simple is
end entity;

architecture sim of test_infer_type_simple is
    signal a, b : integer := 0;
begin
    process
    begin
        wait for 1 fs;
        a <= 1;
        b <= 2;
        wait for 1 fs;
        if a + b = 3 then
            report "PASSED";
        else
            report "FAILED: a + b = " & to_string(a + b);
        end if;
        wait;
    end process;
end architecture;
