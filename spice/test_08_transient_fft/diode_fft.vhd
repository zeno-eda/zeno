-- Benchmark 08: Non-Linear Resonant Diode Clipper Transient FFT
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity diode_fft is
end entity;

architecture sim of diode_fft is
    terminal p_in, node_1, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_1;
    quantity v_l across i_l through node_1 to node_out;
    quantity v_c across i_c through node_out to ground;
    quantity v_d across i_d through node_out to ground;

    constant IS_CONST : real := 1.0e-14;
    constant VT_CONST : real := 0.026;
begin
    v_in == 5.0;
    v_r == i_r * 100.0;
    v_l == 100.0e-9 * i_l'dot;
    i_c == 10.0e-12 * v_c'dot;
    i_d == IS_CONST * (exp(v_c / VT_CONST) - 1.0);

    process
    begin
        wait for 50 ns;
        wait;
    end process;
end architecture;
