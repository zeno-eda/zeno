package pkg_sb_a is
    type item_t is record
        a : integer;
        b : integer;
    end record;
    type item_arr_t is array (integer range <>) of item_t;
    type item_arr_ptr_t is access item_arr_t;

    type holder_pt_t is protected
        procedure set_item(idx, va, vb : integer);
        impure function get_sum(idx : integer) return integer;
        impure function get_left return integer;
        impure function get_right return integer;
        impure function get_len return integer;
    end protected;
end package pkg_sb_a;

package body pkg_sb_a is
    type holder_pt_t is protected body
        constant DEF_IDX  : integer := 1;
        variable tmpl     : item_arr_t(DEF_IDX to DEF_IDX) := (DEF_IDX => (a => 0, b => 0));
        variable ptr      : item_arr_ptr_t := new item_arr_t'(tmpl);

        procedure set_item(idx, va, vb : integer) is
        begin
            ptr(idx).a := va;
            ptr(idx).b := vb;
        end procedure;

        impure function get_sum(idx : integer) return integer is
        begin
            return ptr(idx).a + ptr(idx).b;
        end function;

        impure function get_left return integer is
        begin
            return ptr'left;
        end function;

        impure function get_right return integer is
        begin
            return ptr'right;
        end function;

        impure function get_len return integer is
        begin
            return ptr'length;
        end function;
    end protected body;
end package body pkg_sb_a;

package pkg_sb_b is
    type holder_pt_t is protected
        impure function wrong_pkg return boolean;
    end protected;
end package pkg_sb_b;

package body pkg_sb_b is
    type holder_pt_t is protected body
        impure function wrong_pkg return boolean is
        begin
            return true;
        end function;
    end protected body;
end package body pkg_sb_b;

library ieee;
use ieee.std_logic_1164.all;
use work.pkg_sb_a.all;

entity test_access_array_bounds is
end entity test_access_array_bounds;

architecture sim of test_access_array_bounds is
begin
    main : process
        variable h : holder_pt_t;
        variable p : item_arr_ptr_t;
    begin
        -- 1. Unqualified holder_pt_t must resolve to explicitly use'd pkg_sb_a (not pkg_sb_b)
        -- 2. 1-to-1 allocated access array must index at (1) and report bounds 1..1 (len 1)
        assert h.get_left = 1 report "ERROR: expected left=1" severity failure;
        assert h.get_right = 1 report "ERROR: expected right=1" severity failure;
        assert h.get_len = 1 report "ERROR: expected len=1" severity failure;
        h.set_item(1, 17, 25);
        assert h.get_sum(1) = 42 report "ERROR: expected sum=42" severity failure;

        -- 3. Dynamic subtype allocation new item_arr_t(5 to 8) must report bounds 5..8 (len 4)
        p := new item_arr_t(5 to 8);
        assert p'left = 5 report "ERROR: expected p'left=5" severity failure;
        assert p'right = 8 report "ERROR: expected p'right=8" severity failure;
        assert p'length = 4 report "ERROR: expected p'length=4" severity failure;
        p(5).a := 10;
        p(8).b := 32;
        assert (p(5).a + p(8).b) = 42 report "ERROR: expected dynamic sum=42" severity failure;

        report "PASSED: test_access_array_bounds";
        wait;
    end process main;
end architecture sim;
