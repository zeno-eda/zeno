-- Regression test for implicit deallocate(P) setting P to null and not
-- swallowing user-defined or protected-type methods named Deallocate.

use std.textio.all;

package dealloc_pkg is
    type holder_t is protected
        procedure set_name (s : string);
        impure function is_set return boolean;
        procedure clear;
        procedure deallocate;
        impure function dealloc_calls return integer;
    end protected;
end package;

package body dealloc_pkg is
    type holder_t is protected body
        variable ptr   : line := null;
        variable calls : integer := 0;

        procedure set_name (s : string) is
        begin
            deallocate(ptr);
            ptr := new string'(s);
        end procedure;

        impure function is_set return boolean is
        begin
            return ptr /= null;
        end function;

        procedure clear is
        begin
            deallocate(ptr);
        end procedure;

        procedure deallocate is
        begin
            calls := calls + 1;
            clear;
        end procedure;

        impure function dealloc_calls return integer is
        begin
            return calls;
        end function;
    end protected body;
end package body;

use std.textio.all;
use work.dealloc_pkg.all;

entity test_deallocate is
end entity;

architecture sim of test_deallocate is
    shared variable h : holder_t;
begin
    main : process
        variable l : line := null;
    begin
        l := new string'("hello");
        assert l /= null report "l should be non-null" severity failure;
        deallocate(l);
        assert l = null report "deallocate(l) should set l to null" severity failure;

        assert not h.is_set report "h should start unset" severity failure;
        h.set_name("abc");
        assert h.is_set report "h should be set" severity failure;
        h.clear;
        assert not h.is_set report "h.clear should reset ptr to null" severity failure;

        h.set_name("xyz");
        h.deallocate;
        assert not h.is_set report "h.deallocate should clear ptr" severity failure;
        assert h.dealloc_calls = 1
            report "h.deallocate method must execute"
            severity failure;

        report "PASSED: test_deallocate";
        std.env.stop(0);
    end process;
end architecture;
