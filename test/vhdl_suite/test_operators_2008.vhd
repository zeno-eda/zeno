-- test_operators_2008.vhd
entity test_operators_2008 is
end entity;

architecture sim of test_operators_2008 is
    signal v1 : bit_vector(0 to 3) := "1111";
    signal v2 : bit_vector(0 to 3) := "0000";
    signal v3 : bit_vector(0 to 3) := "1010";
    
    signal red_and_1, red_and_2 : bit;
    signal red_or_1, red_or_2 : bit;
    signal red_xor_1, red_xor_2 : bit;
begin
    process
    begin
        -- Logic reduction operators
        red_and_1 <= and v1; -- '1'
        red_and_2 <= and v3; -- '0'
        
        red_or_1 <= or v2;   -- '0'
        red_or_2 <= or v3;   -- '1'
        
        red_xor_1 <= xor v1; -- '0' (even number of 1s)
        red_xor_2 <= xor v3; -- '0'
        
        wait for 1 fs;
        
        assert red_and_1 = '1' report "FAILED: red_and 1" severity error;
        assert red_and_2 = '0' report "FAILED: red_and 2" severity error;
        assert red_or_1 = '0' report "FAILED: red_or 1" severity error;
        assert red_or_2 = '1' report "FAILED: red_or 2" severity error;
        
        report "PASSED: VHDL-2008 operators";
        wait;
    end process;
end architecture;
