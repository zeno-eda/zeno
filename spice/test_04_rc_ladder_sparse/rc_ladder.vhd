-- Benchmark 04: 8-Stage Distributed RC Ladder (Sparse Markowitz Factorization)
library ieee;
use ieee.electrical_systems.all;

entity rc_ladder is
end entity;

architecture sim of rc_ladder is
    terminal p_in, n1, n2, n3, n4, n5, n6, n7, n8 : electrical;
    quantity v_in across i_in through p_in to ground;

    quantity v_r1 across i_r1 through p_in to n1;
    quantity v_c1 across i_c1 through n1 to ground;

    quantity v_r2 across i_r2 through n1 to n2;
    quantity v_c2 across i_c2 through n2 to ground;

    quantity v_r3 across i_r3 through n2 to n3;
    quantity v_c3 across i_c3 through n3 to ground;

    quantity v_r4 across i_r4 through n3 to n4;
    quantity v_c4 across i_c4 through n4 to ground;

    quantity v_r5 across i_r5 through n4 to n5;
    quantity v_c5 across i_c5 through n5 to ground;

    quantity v_r6 across i_r6 through n5 to n6;
    quantity v_c6 across i_c6 through n6 to ground;

    quantity v_r7 across i_r7 through n6 to n7;
    quantity v_c7 across i_c7 through n7 to ground;

    quantity v_r8 across i_r8 through n7 to n8;
    quantity v_c8 across i_c8 through n8 to ground;
begin
    v_in == 10.0;

    v_r1 == i_r1 * 500.0;
    i_c1 == 2.0e-12 * v_c1'dot;

    v_r2 == i_r2 * 500.0;
    i_c2 == 2.0e-12 * v_c2'dot;

    v_r3 == i_r3 * 500.0;
    i_c3 == 2.0e-12 * v_c3'dot;

    v_r4 == i_r4 * 500.0;
    i_c4 == 2.0e-12 * v_c4'dot;

    v_r5 == i_r5 * 500.0;
    i_c5 == 2.0e-12 * v_c5'dot;

    v_r6 == i_r6 * 500.0;
    i_c6 == 2.0e-12 * v_c6'dot;

    v_r7 == i_r7 * 500.0;
    i_c7 == 2.0e-12 * v_c7'dot;

    v_r8 == i_r8 * 500.0;
    i_c8 == 2.0e-12 * v_c8'dot;

    process
    begin
        wait for 60 ns;
        wait;
    end process;
end architecture;
