-- Benchmark 02: Underdamped RLC Second-Order Resonator (Q = 5.0, f0 = 159 MHz)
library ieee;
use ieee.electrical_systems.all;

entity rlc_resonance is
end entity;

architecture sim of rlc_resonance is
    terminal p_in, node_1, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_1;
    quantity v_l across i_l through node_1 to node_out;
    quantity v_c across i_c through node_out to ground;
begin
    v_in == 5.0;
    v_r == i_r * 20.0;
    v_l == 100.0e-9 * i_l'dot;
    i_c == 10.0e-12 * v_c'dot;

    process
    begin
        wait for 40 ns;
        wait;
    end process;
end architecture;
