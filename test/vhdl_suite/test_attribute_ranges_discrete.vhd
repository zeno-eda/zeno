-- test_attribute_ranges_discrete.vhd
-- Verifies parsing and simulation behavior of 'range and 'reverse_range attributes in discrete ranges.

library ieee;
use ieee.std_logic_1164.all;

entity test_attribute_ranges_discrete is
end entity test_attribute_ranges_discrete;

architecture sim of test_attribute_ranges_discrete is
    signal src  : std_logic_vector(3 downto 0) := "1100";
    signal dst1 : std_logic_vector(0 to 3)     := "0000";
    signal dst2 : std_logic_vector(3 downto 0) := "0000";
begin
    process
    begin
        -- For-loop with src'range (3 downto 0)
        for i in src'range loop
            dst1(3 - i) <= src(i);
        end loop;

        -- For-loop with src'reverse_range (0 to 3)
        for i in src'reverse_range loop
            dst2(i) <= src(i);
        end loop;

        wait for 1 ns;
        assert dst1 = "1100" report "FAILED: dst1 with src'range" severity failure;
        assert dst2 = "1100" report "FAILED: dst2 with src'reverse_range" severity failure;

        report "PASSED: test_attribute_ranges_discrete";
        wait;
    end process;
end architecture sim;
