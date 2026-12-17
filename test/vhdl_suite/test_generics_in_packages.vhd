-- test_generics_in_packages.vhd
-- Tests VHDL-2008 constant generics in packages: instantiate generic_pkg_2
-- with value => 17 and verify the exported constant.
-- Translated from vhdl_2008/tb_generics_in_packages.vhd

package generic_pkg_2 is
  generic (
    value : integer);

  constant my_value : integer := value;
end package;

package my_pkg_2 is new work.generic_pkg_2
  generic map (
    value => 17);

entity test_generics_in_packages is
end entity;

architecture tb of test_generics_in_packages is
begin
  process is
  begin
    assert work.my_pkg_2.my_value = 17
      report "FAILED: my_pkg_2.my_value should be 17" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
