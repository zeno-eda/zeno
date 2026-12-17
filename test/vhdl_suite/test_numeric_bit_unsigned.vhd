library ieee;
use ieee.numeric_bit_unsigned.all;

entity test_numeric_bit_unsigned is
end entity;

architecture test of test_numeric_bit_unsigned is
begin
    process
        variable v1 : bit_vector(3 downto 0) := "0010"; -- 2
        variable v2 : bit_vector(3 downto 0) := "0011"; -- 3
        variable v3 : bit_vector(3 downto 0);
    begin
        v3 := v1 + v2; -- should be "0101" (5)
        wait for 1 ps;
        assert v3 = "0101" report "FAILED: numeric_bit_unsigned addition got " & to_string(v3) severity error;
        report "PASSED";
        wait;
    end process;
end architecture;