-- test_function_generic_in_package.vhd
-- Tests VHDL-2008 function generics in packages: a generic package is instantiated
-- with a concrete function (square), and the composed repeat function is called.
-- Translated from vhdl_2008/tb_function_generic_in_package.vhd

package generic_pkg_1 is
  generic (
    function operation (value : integer) return integer);

  function repeat (
    constant value   : integer;
    constant n_times : positive)
    return integer;
end package;

package body generic_pkg_1 is
  function repeat (
    constant value   : integer;
    constant n_times : positive)
    return integer is
    variable return_value : integer := value;
  begin
    for i in 1 to n_times loop
      return_value := operation(return_value);
    end loop;
    return return_value;
  end;
end package body generic_pkg_1;

package operations_pkg is
  function square (
    constant value : integer)
    return integer;
end package operations_pkg;

package body operations_pkg is
  function square (
    constant value : integer)
    return integer is
  begin
    return value * value;
  end;
end package body operations_pkg;

package my_pkg_1 is new work.generic_pkg_1
  generic map (
    operation => work.operations_pkg.square);

entity test_function_generic_in_package is
end entity;

architecture tb of test_function_generic_in_package is
begin
  process is
  begin
    -- square(3)=9, square(9)=81
    assert work.my_pkg_1.repeat(3, 2) = 81
      report "FAILED: repeat(3, 2) with square should be 81" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
