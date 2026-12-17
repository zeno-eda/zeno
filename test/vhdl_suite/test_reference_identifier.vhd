-- test_reference_identifier.vhd
-- Verifies that 'reference' (a VHDL-AMS keyword) can be used freely as a
-- regular VHDL-2008 identifier for record fields, signals, variables, and functions.

library ieee;
use ieee.std_logic_1164.all;

entity test_reference_identifier is
end entity test_reference_identifier;

architecture sim of test_reference_identifier is
    type perm_attr_t is record
        reference : std_ulogic;
        changed   : std_ulogic;
    end record;

    function make_perm(reference : std_ulogic; changed : std_ulogic) return perm_attr_t is
        variable res : perm_attr_t;
    begin
        res.reference := reference;
        res.changed   := changed;
        return res;
    end function;

    signal reference : std_ulogic := '0';
    signal perm      : perm_attr_t := (reference => '0', changed => '0');
begin
    process
        variable v_ref : std_ulogic;
    begin
        wait for 1 ns;
        reference <= '1';
        perm <= make_perm('1', '0');
        wait for 1 ns;

        v_ref := perm.reference;
        assert reference = '1'
            report "FAILED: signal named reference" severity failure;
        assert v_ref = '1'
            report "FAILED: record field named reference" severity failure;
        assert perm.changed = '0'
            report "FAILED: changed field" severity failure;

        report "PASSED: test_reference_identifier";
        wait;
    end process;
end architecture sim;
