-- Benchmark 03: Nonlinear Exponential Diode with RC Filter Load
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity diode_rectifier is
end entity;

architecture sim of diode_rectifier is
    terminal p_in, node_d, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_d;
    quantity v_d across i_d through node_d to node_out;
    quantity v_out across i_out through node_out to ground;

    constant IS_CONST : real := 1.0e-14;
    constant VT_CONST : real := 0.026;
begin
    v_in == 5.0;
    v_r == i_r * 100.0;
    i_d == IS_CONST * (exp(v_d / VT_CONST) - 1.0);
    i_out == 10.0e-12 * v_out'dot + v_out / 1000.0;

    process
    begin
        wait for 30 ns;
        wait;
    end process;
end architecture;
