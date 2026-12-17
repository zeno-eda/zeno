-- test_type_generics_in_packages.vhd
-- Tests VHDL-2008 type generics in packages: instantiate generic_pkg_3
-- with my_type => integer and verify the echo function returns its input.
-- Translated from vhdl_2008/tb_type_generics_in_packages.vhd

package generic_pkg_3 is
  generic (
    type my_type);

  function echo (
    constant value : my_type)
    return my_type;
end package;

package body generic_pkg_3 is
  function echo (
    constant value : my_type)
    return my_type is
  begin
    return value;
  end function echo;
end package body generic_pkg_3;

package my_pkg_3 is new work.generic_pkg_3
  generic map (
    my_type => integer);

entity test_type_generics_in_packages is
end entity;

architecture tb of test_type_generics_in_packages is
begin
  process is
  begin
    assert work.my_pkg_3.echo(17) = 17
      report "FAILED: my_pkg_3.echo(17) should return 17" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
