-- test_array_element_constraints.vhd
-- Verifies chained array index and element constraints (e.g. arr(0 to 3)(3 downto 0)).

library ieee;
use ieee.std_logic_1164.all;

entity test_array_element_constraints is
end entity test_array_element_constraints;

architecture sim of test_array_element_constraints is
    type arr1d is array (natural range <>) of std_logic_vector;
    subtype vec_arr is arr1d(0 to 3)(3 downto 0);
    signal a : vec_arr := (others => "0000");
begin
    process
    begin
        wait for 1 ns;
        assert a(0) = "0000" report "FAILED: a(0) init" severity failure;
        assert a(1) = "0000" report "FAILED: a(1) init" severity failure;

        a(0) <= "1010";
        a(1) <= "0101";
        wait for 1 ns;
        assert a(0) = "1010" report "FAILED: a(0)" severity failure;
        assert a(1) = "0101" report "FAILED: a(1)" severity failure;
        assert a(2) = "0000" report "FAILED: a(2) preserved" severity failure;

        a(0) <= "1111";
        wait for 1 ns;
        assert a(0) = "1111" report "FAILED: a(0) updated" severity failure;
        assert a(1) = "0101" report "FAILED: a(1) preserved" severity failure;

        report "PASSED: test_array_element_constraints";
        wait;
    end process;
end architecture sim;
