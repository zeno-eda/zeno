library ieee;
use ieee.std_logic_1164.all;
use std.env.all;

-- Regression test for VHDL-2019 std.env call_path_vector to_string overloads
-- and overloaded subprogram aliases (as used in OSVVM FileLinePathPkg).
package env_cp_alias_pkg is
    alias file_name is std.env.file_name [return string];
    alias file_path is std.env.file_path [return string];
    alias get_call_path is std.env.get_call_path [return call_path_vector_ptr];
    alias to_string is std.env.to_string [call_path_vector, string return string];
    alias to_string is std.env.to_string [call_path_vector_ptr, string return string];
end package env_cp_alias_pkg;

library ieee;
use ieee.std_logic_1164.all;
use work.env_cp_alias_pkg.all;

entity test_env_call_path_aliases is
end entity test_env_call_path_aliases;

architecture sim of test_env_call_path_aliases is
begin
    main : process
        variable cp : std.env.call_path_vector_ptr := null;
    begin
        assert to_string(cp, ",")'length >= 0
            report "to_string failed"
            severity failure;
        report "PASSED: test_env_call_path_aliases";
        std.env.stop(0);
    end process main;
end architecture sim;
