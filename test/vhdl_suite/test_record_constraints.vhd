library ieee;
use ieee.std_logic_1164.all;

entity test_record_constraints is
end entity;

architecture sim of test_record_constraints is
    type unconstrained_rec is record
        data : std_logic_vector;
    end record;

    -- Using Zeno's custom (record field_name(constraint)) syntax
    subtype constrained_rec is unconstrained_rec(record data(3 downto 0));

    signal r1 : constrained_rec;
begin
    process
        variable r2 : constrained_rec;
    begin
        -- Verify initial value is of correct length
        assert r1.data'length = 4 report "FAILED: signal data length is " & integer'image(r1.data'length) severity error;
        assert r2.data'length = 4 report "FAILED: variable data length is " & integer'image(r2.data'length) severity error;

        -- Verify we can write to it
        r2.data := "1010";
        assert r2.data = "1010" report "FAILED: write and read from constrained record variable" severity error;

        r1.data <= "1100";
        wait for 1 fs;
        assert r1.data = "1100" report "FAILED: write and read from constrained record signal" severity error;

        report "PASSED: Record constraints and subtypes";
        wait;
    end process;
end architecture;
