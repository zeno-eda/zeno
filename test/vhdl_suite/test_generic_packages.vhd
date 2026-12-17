-- test_generic_packages.vhd
package math_pkg is
    generic (FACTOR : integer);
    constant C : integer := FACTOR * 10;
end package;

entity test_generic_packages is
end entity;

architecture sim of test_generic_packages is
    package my_math is new work.math_pkg generic map (FACTOR => 5);
begin
    process
        variable val : integer;
    begin
        val := my_math.C;
        assert val = 50 report "FAIL: generic package constant" severity error;
        
        report "PASSED: Generic Packages";
        wait;
    end process;
end architecture;
