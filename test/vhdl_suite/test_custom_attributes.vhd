-- test_custom_attributes.vhd
library ieee;
use ieee.std_logic_1164.all;

entity test_custom_attributes is
end entity;

architecture sim of test_custom_attributes is
    -- Declare custom attributes
    attribute debug_flag  : boolean;
    attribute delay_limit : delay_length; -- VHDL physical type (subset of time)
    attribute description : string;

    -- Declare objects to attach attributes to
    signal sig : std_logic := '0';
    constant c : integer := 42;

    -- Attach attributes to objects
    attribute debug_flag of sig : signal is true;
    attribute delay_limit of c  : constant is 10 ns;
    attribute description of sig : signal is "This is a test signal";

begin
    process
        variable var : boolean := false;
        -- Declare custom attribute for variable
        attribute var_attr : string;
        attribute var_attr of var : variable is "var_value";
    begin
        wait for 10 fs;

        -- Verify attributes can be queried at runtime using the ' designator
        assert sig'debug_flag = true 
            report "FAIL: sig'debug_flag should be true" severity failure;

        assert c'delay_limit = 10 ns 
            report "FAIL: c'delay_limit should be 10 ns" severity failure;

        assert sig'description = "This is a test signal" 
            report "FAIL: sig'description check failed" severity failure;

        assert var'var_attr = "var_value" 
            report "FAIL: var'var_attr should be var_value" severity failure;

        report "PASSED";
        wait;
    end process;
end architecture;
