library ieee;
use ieee.electrical_systems.all;

entity test_ams_ac_spectrum is
end entity;

architecture sim of test_ams_ac_spectrum is
    quantity v_src : real spectrum 1.0, 0.0;
    terminal p_in, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_out;
    quantity v_out across i_c through node_out to ground;
begin
    v_in == v_src;
    v_r == i_r * 1000.0;
    i_c == 10.0e-9 * v_out'dot;

    process
    begin
        wait for 10 ns;
        assert v_src = 1.0 report "v_src mismatch" severity failure;
        report "PASSED";
        wait;
    end process;
end architecture;
