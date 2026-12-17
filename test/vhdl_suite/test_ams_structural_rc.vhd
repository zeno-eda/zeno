-- test_ams_structural_rc.vhd
library ieee;
use ieee.electrical_systems.all;

entity ams_resistor is
    generic (r_val : real := 1000.0);
    port (terminal p, m : electrical);
end entity;

architecture beh of ams_resistor is
    quantity v across i through p to m;
begin
    v == i * r_val;
end architecture;

library ieee;
use ieee.electrical_systems.all;

entity ams_capacitor is
    generic (c_val : real := 10.0e-12);
    port (terminal p, m : electrical);
end entity;

architecture beh of ams_capacitor is
    quantity v across i through p to m;
begin
    i == c_val * v'dot;
end architecture;

library ieee;
use ieee.electrical_systems.all;

entity test_ams_structural_rc is
end entity;

architecture sim of test_ams_structural_rc is
    terminal p_in, node_mid : electrical;
    -- Step source: 10 V
    quantity v_in across i_in through p_in to ground;
    -- Intermediate node voltage quantity
    quantity v_mid across node_mid to ground;
begin
    -- 10V step
    v_in == 10.0;

    -- Instantiate hierarchical sub-components
    R1 : entity work.ams_resistor(beh)
        generic map (r_val => 1000.0)
        port map (p => p_in, m => node_mid);

    C1 : entity work.ams_capacitor(beh)
        generic map (c_val => 10.0e-12)
        port map (p => node_mid, m => ground);

    process
    begin
        wait for 0 fs;
        assert abs(v_mid) < 0.05 report "FAIL: initial v_mid non-zero" severity error;

        -- At t = 10 ns (1 tau): v_mid = 10 * (1 - e^-1) = 6.3212 V
        wait for 10 ns;
        assert abs(v_mid - 6.3212) < 0.15 report "FAIL: v_mid at 1tau mismatch" severity error;

        -- At t = 20 ns (2 tau): v_mid = 10 * (1 - e^-2) = 8.6466 V
        wait for 10 ns;
        assert abs(v_mid - 8.6466) < 0.15 report "FAIL: v_mid at 2tau mismatch" severity error;

        -- At t = 50 ns (5 tau): v_mid = 10 * (1 - e^-5) = 9.9326 V
        wait for 30 ns;
        assert abs(v_mid - 9.9326) < 0.10 report "FAIL: v_mid at 5tau mismatch" severity error;

        report "PASSED: VHDL-AMS hierarchical structural RC circuit";
        wait;
    end process;
end architecture;
