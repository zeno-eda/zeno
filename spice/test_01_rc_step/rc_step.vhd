-- Benchmark 01: RC Step Transient Response
library ieee;
use ieee.electrical_systems.all;

entity rc_step is
end entity;

architecture sim of rc_step is
    terminal p_in, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_out;
    quantity v_c across i_c through node_out to ground;
begin
    v_in == 10.0;
    v_r == i_r * 1000.0;
    i_c == 10.0e-12 * v_c'dot;

    process
    begin
        wait for 50 ns;
        wait;
    end process;
end architecture;
