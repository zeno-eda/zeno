library ieee;
use ieee.std_logic_1164.all;

entity test_overloading_arrays is
end entity;

architecture sim of test_overloading_arrays is
    type custom_bit_vector is array (natural range <>) of bit;
    type custom_logic_vector is array (natural range <>) of std_logic;

    -- Overload on different array types
    function count_elements(x : custom_bit_vector) return integer is
    begin
        return x'length;
    end function;

    function count_elements(x : custom_logic_vector) return integer is
    begin
        return x'length * 2; -- Just a different return value for testing distinction
    end function;

    signal s_bit : custom_bit_vector(0 to 3) := (others => '0');
    signal s_logic : custom_logic_vector(0 to 3) := (others => '0');

begin
    process
        variable v_int : integer;
    begin
        -- Test 1: Passing custom_bit_vector resolves to custom_bit_vector overload
        v_int := count_elements(s_bit);
        assert v_int = 4 report "FAILED: count_elements for custom_bit_vector" severity error;

        -- Test 2: Passing custom_logic_vector resolves to custom_logic_vector overload
        v_int := count_elements(s_logic);
        assert v_int = 8 report "FAILED: count_elements for custom_logic_vector" severity error;

        report "PASSED: Array Type Overloading";
        wait;
    end process;
end architecture;
