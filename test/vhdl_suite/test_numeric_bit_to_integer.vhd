library ieee;
use ieee.numeric_bit.all;

entity test_numeric_bit_to_integer is
end entity;

architecture sim of test_numeric_bit_to_integer is
    signal u : unsigned(1 downto 0) := "11";
    signal s : signed(1 downto 0) := "11"; -- -1 in signed
begin
    process
        variable v_int : integer;
    begin
        wait for 1 fs;
        -- Test unsigned
        v_int := to_integer(u);
        assert v_int = 3 report "FAILED: numeric_bit to_integer(unsigned) got " & integer'image(v_int) severity error;

        -- Test signed
        v_int := to_integer(s);
        assert v_int = -1 report "FAILED: numeric_bit to_integer(signed) got " & integer'image(v_int) severity error;

        report "PASSED: numeric_bit to_integer test";
        wait;
    end process;
end architecture;
