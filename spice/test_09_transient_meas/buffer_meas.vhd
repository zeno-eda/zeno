library ieee;
use ieee.electrical_systems.all;

entity buffer_meas is
end entity buffer_meas;

architecture sim of buffer_meas is
    terminal p_in, mid, p_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r1 across i_r1 through p_in to mid;
    quantity v_c1 across i_c1 through mid to ground;
    quantity v_r2 across i_r2 through mid to p_out;
    quantity v_c2 across i_c2 through p_out to ground;
begin
    v_in == 5.0;

    v_r1 == i_r1 * 1000.0;
    i_c1 == 10.0e-12 * v_c1'dot;

    v_r2 == i_r2 * 1000.0;
    i_c2 == 10.0e-12 * v_c2'dot;

    process
    begin
        wait for 80 ns;
        wait;
    end process;
end architecture sim;
