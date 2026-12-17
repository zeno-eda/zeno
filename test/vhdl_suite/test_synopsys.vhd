library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;
use ieee.std_logic_unsigned.all;
use ieee.std_logic_misc.all;

entity test_synopsys is
end entity;

architecture test of test_synopsys is
begin
    process
        variable v1 : std_logic_vector(3 downto 0) := "0010"; -- 2
        variable v2 : std_logic_vector(3 downto 0) := "0011"; -- 3
        variable v3 : std_logic_vector(3 downto 0);
        
        variable u1 : unsigned(3 downto 0) := "0010";
        variable u2 : unsigned(3 downto 0) := "0011";
        variable u3 : unsigned(3 downto 0);
        
        variable v_ones  : std_logic_vector(3 downto 0) := "1111";
        variable v_zeros : std_logic_vector(3 downto 0) := "0000";
        variable v_xor1  : std_logic_vector(3 downto 0) := "1010";
        variable v_xor2  : std_logic_vector(3 downto 0) := "1011";
    begin
        -- std_logic_unsigned test
        v3 := v1 + v2;
        assert v3 = "0101" report "std_logic_unsigned + failed" severity failure;
        
        v3 := v2 - v1;
        assert v3 = "0001" report "std_logic_unsigned - failed" severity failure;
        
        v3 := v1 * v2;
        assert v3 = "0110" report "std_logic_unsigned * failed" severity failure;
        
        v3 := v1 + 3;
        assert v3 = "0101" report "std_logic_unsigned + integer failed" severity failure;
        
        v3 := 3 - v1;
        assert v3 = "0001" report "std_logic_unsigned integer - failed" severity failure;

        -- std_logic_arith test
        u3 := u1 + u2;
        assert u3 = "0101" report "std_logic_arith + failed" severity failure;
        
        u3 := u2 - u1;
        assert u3 = "0001" report "std_logic_arith - failed" severity failure;
        
        u3 := u1 * u2;
        assert u3 = "0110" report "std_logic_arith * failed" severity failure;

        -- std_logic_misc test
        assert and_reduce(v1) = '0' report "and_reduce failed" severity failure;
        assert and_reduce(v_ones) = '1' report "and_reduce failed" severity failure;
        assert nand_reduce(v_ones) = '0' report "nand_reduce failed" severity failure;
        assert or_reduce(v1) = '1' report "or_reduce failed" severity failure;
        assert or_reduce(v_zeros) = '0' report "or_reduce failed" severity failure;
        assert nor_reduce(v_zeros) = '1' report "nor_reduce failed" severity failure;
        assert xor_reduce(v_xor1) = '0' report "xor_reduce failed" severity failure;
        assert xor_reduce(v_xor2) = '1' report "xor_reduce failed" severity failure;
        assert xnor_reduce(v_xor2) = '0' report "xnor_reduce failed" severity failure;
        
        wait for 1 ps;
        report "PASSED";
        wait;
    end process;
end architecture;