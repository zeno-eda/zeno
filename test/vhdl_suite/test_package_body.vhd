library ieee, work;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use std.textio.all;

-- package declaration
package util is
  function add(a, b : integer) return integer;
  procedure write_test_file(file_name: string);
end;

package body util is
  function add(a, b : integer) return integer is
  begin
    return a + b;
  end function add;

  procedure write_test_file(file_name: string) is
    file     out_file: text is out file_name;
    variable out_line: line;
  begin
    for i in 0 to 7 loop
      write(out_line, "test #" & integer'image(i));
      writeline(out_file, out_line);
    end loop;
  end procedure;
end;

use work.util.add;

entity test_package_body is
end entity;

architecture tb of test_package_body is
begin
  process is
  begin
    assert add(42, 7) = 49 report "FAILED: unable to call package function!" severity failure;
    report "PASSED";
    wait;
  end process;
end architecture tb;
