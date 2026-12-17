-- Benchmark 10: Nonlinear Exponential Diode Attenuator DC Transfer Function
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity diode_tf is
end entity;

architecture sim of diode_tf is
    terminal p_in, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r1 across i_r1 through p_in to node_out;
    quantity v_out across i_d through node_out to ground;
    quantity v_r2 across i_r2 through node_out to ground;

    constant IS_CONST : real := 1.0e-14;
    constant VT_CONST : real := 0.02586492; -- kT/q at T = 300.15 K
begin
    v_in == 2.0;
    v_r1 == i_r1 * 1000.0;
    i_d == IS_CONST * (exp(v_out / VT_CONST) - 1.0);
    v_r2 == i_r2 * 2000.0;
end architecture;
