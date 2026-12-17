-- test_ams_record_nature.vhd
library ieee;
use ieee.electrical_systems.all;

entity test_ams_record_nature is
end entity;

architecture sim of test_ams_record_nature is
    nature electro_bundle is record
        wire_a : electrical;
        wire_b : electrical;
    end record;

    terminal bundle_t : electro_bundle;
    quantity va across ia through bundle_t.wire_a to ground;
    quantity vb across ib through bundle_t.wire_b to ground;
begin
    va == 3.3;
    vb == 5.0;

    process
    begin
        wait for 10 fs;
        assert abs(va - 3.3) < 0.05 report "FAIL: va mismatch" severity error;
        assert abs(vb - 5.0) < 0.05 report "FAIL: vb mismatch" severity error;

        report "PASSED: VHDL-AMS record nature";
        wait;
    end process;
end architecture;
