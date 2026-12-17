library ieee;
use ieee.std_logic_1164.all;

entity test_vector_slice_alias is
end entity;

architecture sim of test_vector_slice_alias is
    signal byte : std_logic_vector(7 downto 0) := "00000000";
    alias high_nibble : std_logic_vector(3 downto 0) is byte(7 downto 4);
begin
    process
    begin
        high_nibble <= "1010";
        wait for 1 fs;
        assert byte = "10100000" report "FAILED: byte is " & to_string(byte) severity error;
        
        report "PASSED: Vector slice alias";
        wait;
    end process;
end architecture;
