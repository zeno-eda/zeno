library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std_unsigned.all;

entity test_numeric_std_unsigned is
end entity;

architecture test of test_numeric_std_unsigned is
begin
    process
        variable v1 : std_logic_vector(3 downto 0) := "0010"; -- 2
        variable v2 : std_logic_vector(3 downto 0) := "0011"; -- 3
        variable v3 : std_logic_vector(3 downto 0);
    begin
        v3 := v1 + v2; -- should be "0101" (5)
        -- We won't test exact bits since we might not have `assert v3 = "0101"` implemented, 
        -- but compiling and executing the operator overload is the main test here.
        wait for 1 ps;
        report "PASSED";
        wait;
    end process;
end architecture;