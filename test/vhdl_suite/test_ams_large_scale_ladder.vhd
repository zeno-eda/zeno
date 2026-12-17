-- test_ams_large_scale_ladder.vhd
-- Stresses large-scale matrix formulation, multi-node KCL/KVL resolution,
-- and unboxed memory pool stability over an 8-stage distributed RC network.
library ieee;
use ieee.electrical_systems.all;

entity test_ams_large_scale_ladder is
end entity;

architecture sim of test_ams_large_scale_ladder is
    -- 9 nodes: n0 (source) to n8 (open termination)
    terminal n0, n1, n2, n3, n4, n5, n6, n7, n8 : electrical;

    -- Source branch
    quantity v_in across i_in through n0 to ground;

    -- 8 series resistor branches (1 kOhm each)
    quantity vr1 across ir1 through n0 to n1;
    quantity vr2 across ir2 through n1 to n2;
    quantity vr3 across ir3 through n2 to n3;
    quantity vr4 across ir4 through n3 to n4;
    quantity vr5 across ir5 through n4 to n5;
    quantity vr6 across ir6 through n5 to n6;
    quantity vr7 across ir7 through n6 to n7;
    quantity vr8 across ir8 through n7 to n8;

    -- 8 shunt capacitor branches (10 pF each)
    quantity vc1 across ic1 through n1 to ground;
    quantity vc2 across ic2 through n2 to ground;
    quantity vc3 across ic3 through n3 to ground;
    quantity vc4 across ic4 through n4 to ground;
    quantity vc5 across ic5 through n5 to ground;
    quantity vc6 across ic6 through n6 to ground;
    quantity vc7 across ic7 through n7 to ground;
    quantity vc8 across ic8 through n8 to ground;
begin
    -- 8.0 V source drive
    v_in == 8.0;

    -- Resistor constitutive equations
    vr1 == ir1 * 1000.0;
    vr2 == ir2 * 1000.0;
    vr3 == ir3 * 1000.0;
    vr4 == ir4 * 1000.0;
    vr5 == ir5 * 1000.0;
    vr6 == ir6 * 1000.0;
    vr7 == ir7 * 1000.0;
    vr8 == ir8 * 1000.0;

    -- Capacitor constitutive equations (i = C * dV/dt)
    ic1 == 10.0e-12 * vc1'dot;
    ic2 == 10.0e-12 * vc2'dot;
    ic3 == 10.0e-12 * vc3'dot;
    ic4 == 10.0e-12 * vc4'dot;
    ic5 == 10.0e-12 * vc5'dot;
    ic6 == 10.0e-12 * vc6'dot;
    ic7 == 10.0e-12 * vc7'dot;
    ic8 == 10.0e-12 * vc8'dot;

    process
    begin
        -- Initial check at t = 1 fs
        wait for 1 fs;
        assert abs(vc1) < 0.1 report "FAIL: vc1 initial non-zero" severity error;
        assert abs(vc8) < 0.1 report "FAIL: vc8 initial non-zero" severity error;

        -- At t = 10 ns: Signal propagates down ladder: vc1 > vc3 > vc5 > vc8
        wait for 10 ns;
        assert vc1 > vc3 report "FAIL: delay monotonicity vc1 vs vc3" severity error;
        assert vc3 > vc5 report "FAIL: delay monotonicity vc3 vs vc5" severity error;
        assert vc5 > vc8 report "FAIL: delay monotonicity vc5 vs vc8" severity error;

        -- At t = 60 ns: Monotonic diffusion profile across all 8 stages
        wait for 50 ns;
        assert vc1 > 5.0 and vc1 < 7.5 report "FAIL: vc1 mismatch at 60 ns" severity error;
        assert vc8 > 0.2 and vc8 < 1.5 report "FAIL: vc8 mismatch at 60 ns" severity error;
        assert (vc1 > vc2) and (vc2 > vc3) and (vc3 > vc4) and (vc4 > vc5) and (vc5 > vc6) and (vc6 > vc7) and (vc7 > vc8)
            report "FAIL: non-monotonic ladder profile at 60 ns" severity error;

        report "PASSED: VHDL-AMS large-scale 8-stage RC ladder network";
        wait;
    end process;
end architecture;
