-- test_ams_basic.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_basic is
end entity;

architecture sim of test_ams_basic is
    terminal p, n : electrical;
    quantity v across i through p to n;
    quantity q_free : real := 0.0;
    signal s : bit := '0';
begin
    -- Simultaneous statement
    v == i * 100.0;

    process
    begin
        -- Break statement
        break q_free => 1.5 when s = '1';

        wait for 10 fs;
        assert q_free = 0.0 report "FAIL: initial quantity" severity error;

        s <= '1';
        wait for 10 fs;
        
        report "PASSED: VHDL-AMS basic constructs";
        wait;
    end process;
end architecture;
