-- Benchmark 07: Nonlinear Exponential Diode DC Parameter Sweep
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity diode_dc is
end entity;

architecture sim of diode_dc is
    terminal p_in, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_out;
    quantity v_out across i_d through node_out to ground;

    constant IS_CONST : real := 1.0e-14;
    constant VT_CONST : real := 0.026;
begin
    v_r == i_r * 100.0;
    i_d == IS_CONST * (exp(v_out / VT_CONST) - 1.0);
end architecture;
