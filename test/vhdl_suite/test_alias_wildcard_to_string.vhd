library ieee;
use ieee.std_logic_1164.all;
use std.textio.all;

-- Regression test for aliasing wildcard builtins like std.standard.to_string
-- (as used in OSVVM LanguageSupport2019Pkg alongside AlertLogPkg):
--   1. typesConformWith must treat VString and array-of-character as conforming.
--   2. specializeWildcards must specialize VUndefined params while keeping
--      symType as VSubprogram (not the bare return type).
--   3. Concatenation (`&`) must not force operands to share the same type via
--      refineRelOperand (e.g. character & to_string(int)).
package alias_wildcard_ts_pkg is
    alias to_string is std.standard.to_string [integer_vector return string];
end package alias_wildcard_ts_pkg;

library ieee;
use ieee.std_logic_1164.all;
use std.textio.all;
use work.alias_wildcard_ts_pkg.all;

entity test_alias_wildcard_to_string is
end entity test_alias_wildcard_to_string;

architecture sim of test_alias_wildcard_to_string is
begin
    main : process
        constant DELIMITER : character := ',';
        variable err_count : integer := 7;
        variable buf       : line;
    begin
        write(buf, justify(to_string(err_count), right, 3) & "  ");
        write(buf, DELIMITER & to_string(err_count));
        assert buf.all = "  7  ,7"
            report "unexpected buffer: " & buf.all
            severity failure;
        report "PASSED: test_alias_wildcard_to_string";
        std.env.stop(0);
    end process main;
end architecture sim;
