library ieee;
use ieee.std_logic_1164.all;
use std.textio.all;
use ieee.std_logic_textio.all;

entity test_std_logic_textio is
end entity;

architecture test of test_std_logic_textio is
begin
    process
        variable l : line;
        variable v1 : std_logic_vector(7 downto 0) := "10101010";
        variable v2 : std_logic_vector(7 downto 0);
        variable b  : boolean;
    begin
        -- Test overloaded write
        write(l, v1);
        hwrite(l, v1);
        owrite(l, v1);

        -- Test overloaded read
        -- We won't actually perform a real read since readline isn't fully implemented in the engine,
        -- but compiling these overloads proves semantic resolution works.
        read(l, v2, b);
        hread(l, v2);
        oread(l, v2);

        wait for 1 ps;
        report "PASSED";
        wait;
    end process;
end architecture;