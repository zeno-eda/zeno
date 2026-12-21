library ieee;
use ieee.std_logic_1164.all;

-- Regression test for return-type-overloaded protected-type methods
-- (e.g. OSVVM NameStorePkg.Find returning integer vs boolean):
--   1. Inside `return find(k) /= -1`, relational operand resolution must not
--      inherit the enclosing boolean return type or pick the boolean overload.
--   2. Inside `assert store.find(k) = id`, lookupProtectedRetType must not
--      blindly take the first overload; it must disambiguate using the RHS type.
package prot_ret_overload_pkg is
    type store_pt is protected
        procedure put(k : integer);
        impure function find(k : integer) return integer;
        impure function find(k : integer) return boolean;
    end protected store_pt;
end package prot_ret_overload_pkg;

package body prot_ret_overload_pkg is
    type store_pt is protected body
        variable stored : integer := -1;

        procedure put(k : integer) is
        begin
            stored := k;
        end procedure put;

        impure function find(k : integer) return integer is
        begin
            if k = stored then
                return 1;
            else
                return -1;
            end if;
        end function find;

        impure function find(k : integer) return boolean is
        begin
            return find(k) /= -1;
        end function find;
    end protected body store_pt;
end package body prot_ret_overload_pkg;

library ieee;
use ieee.std_logic_1164.all;
use work.prot_ret_overload_pkg.all;

entity test_protected_return_overload is
end entity test_protected_return_overload;

architecture sim of test_protected_return_overload is
    shared variable store : store_pt;
begin
    main : process
        variable expected : integer := 1;
    begin
        store.put(42);
        assert store.find(42) = expected
            report "find integer overload mismatch"
            severity failure;
        assert store.find(42)
            report "find boolean overload expected true"
            severity failure;
        assert not store.find(99)
            report "find boolean overload expected false"
            severity failure;
        report "PASSED: test_protected_return_overload";
        std.env.stop(0);
    end process main;
end architecture sim;
