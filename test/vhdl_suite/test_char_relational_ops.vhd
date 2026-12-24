-- Regression test for relational operator type propagation on character
-- and enum literals (both LHS and RHS), mirroring OSVVM TextUtilPkg.to_lower.

package char_ops_pkg is
    function to_lower_c (constant c : character) return character;
    function to_lower_s (constant s : string) return string;
    function to_upper_c (constant c : character) return character;
    function to_upper_s (constant s : string) return string;
    function is_upper_lhs (constant c : character) return boolean;
end package;

package body char_ops_pkg is
    constant OFFSET : integer := character'pos('a') - character'pos('A');

    function "+" (r : character; l : integer) return character is
    begin
        return character'val(character'pos(r) + l);
    end function;

    function "-" (r : character; l : integer) return character is
    begin
        return character'val(character'pos(r) - l);
    end function;

    function is_upper (constant c : character) return boolean is
    begin
        return c >= 'A' and c <= 'Z';
    end function;

    function is_upper_lhs (constant c : character) return boolean is
    begin
        return 'A' <= c and 'Z' >= c;
    end function;

    function is_lower (constant c : character) return boolean is
    begin
        return c >= 'a' and c <= 'z';
    end function;

    function to_lower_c (constant c : character) return character is
    begin
        if is_upper(c) then
            return c + OFFSET;
        else
            return c;
        end if;
    end function;

    function to_lower_s (constant s : string) return string is
        variable res : string(s'range);
    begin
        for i in s'range loop
            res(i) := to_lower_c(s(i));
        end loop;
        return res;
    end function;

    function to_upper_c (constant c : character) return character is
    begin
        if is_lower(c) then
            return c - OFFSET;
        else
            return c;
        end if;
    end function;

    function to_upper_s (constant s : string) return string is
        variable res : string(s'range);
    begin
        for i in s'range loop
            res(i) := to_upper_c(s(i));
        end loop;
        return res;
    end function;
end package body;

library ieee;
use ieee.std_logic_1164.all;
use work.char_ops_pkg.all;

entity test_char_relational_ops is
end entity;

architecture sim of test_char_relational_ops is
begin
    main : process
        variable ch : character;
        variable sl : std_logic;
    begin
        assert to_lower_s("AbCdZ0!") = "abcdz0!"
            report "to_lower_s failed: " & to_lower_s("AbCdZ0!")
            severity failure;
        assert to_upper_s("AbCdZ0!") = "ABCDZ0!"
            report "to_upper_s failed: " & to_upper_s("AbCdZ0!")
            severity failure;

        ch := 'A';
        assert is_upper_lhs(ch) report "is_upper_lhs('A') failed" severity failure;
        assert ch < 'Z' report "'A' < 'Z' failed" severity failure;
        assert character'('A') < character'('a') report "'A' < 'a' failed" severity failure;
        ch := 'm';
        assert not is_upper_lhs(ch) report "is_upper_lhs('m') failed" severity failure;
        assert ch > 'Z' report "'m' > 'Z' failed" severity failure;
        assert '0' < ch report "'0' < 'm' failed" severity failure;

        sl := '0';
        assert sl < '1' report "std_logic '0' < '1' failed" severity failure;
        assert '1' > sl report "std_logic '1' > '0' failed" severity failure;

        report "PASSED: test_char_relational_ops";
        std.env.stop(0);
    end process;
end architecture;
