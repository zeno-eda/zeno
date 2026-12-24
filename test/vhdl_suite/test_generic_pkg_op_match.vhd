package gen_match_pkg is
    generic (
        type ExpectedType;
        type ActualType;
        impure function Match(Actual : ActualType; Expected : ExpectedType) return boolean
    );
    type matcher_pt_t is protected
        impure function eq(a : ActualType; e : ExpectedType) return boolean;
    end protected;
end package gen_match_pkg;

package body gen_match_pkg is
    type matcher_pt_t is protected body
        impure function eq(a : ActualType; e : ExpectedType) return boolean is
        begin
            return Match(a, e);
        end function;
    end protected body;
end package body gen_match_pkg;

package gen_match_int is new work.gen_match_pkg
    generic map (
        ExpectedType => integer,
        ActualType   => integer,
        Match        => "="
    );

package gen_match_intv is new work.gen_match_pkg
    generic map (
        ExpectedType => integer_vector,
        ActualType   => integer_vector,
        Match        => "="
    );

library ieee;
use ieee.std_logic_1164.all;
use work.gen_match_int.all;

entity test_generic_pkg_op_match is
end entity test_generic_pkg_op_match;

architecture sim of test_generic_pkg_op_match is
begin
    main : process
        variable mi  : work.gen_match_int.matcher_pt_t;
        variable miv : work.gen_match_intv.matcher_pt_t;
    begin
        assert mi.eq(42, 42) report "ERROR: int match failed" severity failure;
        assert not mi.eq(42, 43) report "ERROR: int mismatch failed" severity failure;
        assert miv.eq((1, 2, 3), (1, 2, 3)) report "ERROR: intv match failed" severity failure;
        assert not miv.eq((1, 2, 3), (1, 2, 4)) report "ERROR: intv mismatch failed" severity failure;
        report "PASSED: test_generic_pkg_op_match";
        wait;
    end process main;
end architecture sim;
