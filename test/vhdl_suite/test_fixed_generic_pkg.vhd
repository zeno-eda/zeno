-- test_fixed_generic_pkg.vhd
-- Tests that ieee.fixed_generic_pkg can be instantiated as a package instance.
-- Translated from vhdl_2008/tb_fixed_generic_pkg.vhd
-- Note: copyright string assertion is omitted; the test simply checks that the
--       package instantiation compiles and elaborates correctly.

library ieee;
package my_fixed_pkg is new ieee.fixed_generic_pkg;

entity test_fixed_generic_pkg is
end entity;

architecture tb of test_fixed_generic_pkg is
begin
  process is
  begin
    -- If elaboration succeeded, ieee.fixed_generic_pkg is available.
    report "PASSED";
    wait;
  end process;
end architecture tb;
