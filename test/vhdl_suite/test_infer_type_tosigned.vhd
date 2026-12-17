-- test_infer_type_tosigned.vhd
-- Tests inferExprType overload resolution with to_signed
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_infer_type_tosigned is
end entity;

architecture sim of test_infer_type_tosigned is
    signal a : signed(15 downto 0) := (others => '0');
    signal b : signed(7 downto 0) := (others => '0');
begin
    process
    begin
        wait for 1 fs;
        a <= to_signed(1, a'length);
        b <= to_signed(-1, b'length);
        wait for 1 fs;
        if a = "0000000000000001" and b = "11111111" then
            report "PASSED";
        else
            report "FAILED";
        end if;
        wait;
    end process;
end architecture;
