-- test_ams_terminal_nature_attrs.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_terminal_nature_attrs is
end entity;

architecture sim of test_ams_terminal_nature_attrs is
    -- Custom nature with explicit reference terminal
    subtype flux_type is real;
    subtype mmf_type is real;
    nature magnetic is
        flux_type across
        mmf_type through
        mag_gnd reference;

    -- Subtypes via N'across and N'through attributes
    subtype my_voltage is electrical'across;
    subtype my_current is electrical'through;

    terminal n1 : electrical;
    terminal m1 : magnetic;

    quantity v_ref : my_voltage := 0.0;
    quantity i_contrib : my_current := 0.0;
    quantity v_branch across i_branch through n1 to electrical_ref;
    quantity phi_branch across f_branch through m1 to mag_gnd;
begin
    -- Drive n1 via branch quantity: 5 V source in series with 100 ohm to ground (open circuit: i_branch = 0)
    v_branch == 5.0 - i_branch * 100.0;
    i_branch == 0.0;
    v_ref == n1'reference;
    i_contrib == n1'contribution;

    phi_branch == 1.25;
    f_branch == 0.5;

    process
    begin
        wait for 10 fs;
        assert abs(v_ref - 5.0) < 0.05
            report "FAIL: terminal 'reference attribute mismatch"
            severity error;
        assert abs(m1'reference - 1.25) < 0.05
            report "FAIL: custom nature reference terminal mismatch"
            severity error;
        assert abs(i_contrib) < 1.0e-6
            report "FAIL: terminal 'contribution attribute mismatch"
            severity error;

        report "PASSED: VHDL-AMS terminal and nature attributes";
        wait;
    end process;
end architecture;
