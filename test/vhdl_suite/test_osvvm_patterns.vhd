library ieee;
use ieee.std_logic_1164.all;
use ieee.math_real.all;

package osvvm_pat_res_pkg is
    function resolved(s : integer_vector) return integer;
    function resolved_max(s : std_ulogic_vector) return std_ulogic;
    function resolved_max(s : integer_vector) return integer;

    subtype resolved_integer is resolved integer;
    subtype integer_max is resolved_max integer;

    type id_rec_t is record
        id : integer_max;
    end record id_rec_t;

    function make_id(v : integer) return id_rec_t;
end package osvvm_pat_res_pkg;

package body osvvm_pat_res_pkg is
    function resolved(s : integer_vector) return integer is
    begin
        return s(s'low);
    end function resolved;

    function resolved_max(s : std_ulogic_vector) return std_ulogic is
    begin
        return s(s'low);
    end function resolved_max;

    function resolved_max(s : integer_vector) return integer is
        variable m : integer := s(s'low);
    begin
        for i in s'range loop
            if s(i) > m then
                m := s(i);
            end if;
        end loop;
        return m;
    end function resolved_max;

    function make_id(v : integer) return id_rec_t is
    begin
        return (id => v);
    end function make_id;
end package body osvvm_pat_res_pkg;

package osvvm_pat_pkg is
    type dist_t is (UNIFORM, NORMAL);

    type pair_t is record
        val    : integer;
        weight : integer;
    end record pair_t;
    type pair_arr_t is array (natural range <>) of pair_t;

    type list_pt is protected
        procedure add(constant a : in integer);
        procedure add(constant a : in integer_vector; min, max : integer);
        impure function count return integer;
        impure function get(constant idx : in integer := 1) return integer;
        impure function check_flag(constant v : in integer) return integer;
    end protected list_pt;

    type rng_pt is protected
        procedure set_mode(constant d : in dist_t);
        impure function uniform return real;
        impure function normal(constant mean, sd : real) return real;
        impure function next_val(constant lo, hi : integer) return integer;
        impure function weighted_sum(constant tbl : pair_arr_t) return integer;
        impure function pick_overload(constant x : integer) return integer;
        impure function pick_overload(constant x : integer_vector) return integer;
    end protected rng_pt;

    type store_rec_t is record
        a : integer;
        b : integer;
        c : integer;
    end record store_rec_t;
    type store_rec_ptr_t is access store_rec_t;
    type store_arr_t is array (natural range <>) of store_rec_ptr_t;
    type store_arr_ptr_t is access store_arr_t;

    type store_pt is protected
        procedure init_store(constant n : in integer);
        procedure set_entry(constant idx, va, vb, vc : in integer);
        impure function get_sum(constant idx : in integer) return integer;
    end protected store_pt;

    function sum_with_alias(a : integer_vector) return integer;
    function pkg_weighted_sum(tbl : pair_arr_t) return integer;
    function fmt_int(i : integer) return string;
end package osvvm_pat_pkg;

package body osvvm_pat_pkg is
    type list_pt is protected body
        constant MIN_VAL : integer := 0;

        type node_t;
        type node_ptr is access node_t;
        type node_t is record
            val : integer;
            nxt : node_ptr;
        end record node_t;

        variable head : node_ptr := null;

        procedure add(constant a : in integer) is
            variable cur, tmp : node_ptr;
        begin
            if head = null then
                head := new node_t'(a, null);
            elsif a < head.val then
                tmp := head;
                head := new node_t'(a, tmp);
            else
                cur := head;
                loop
                    exit when cur.nxt = null;
                    exit when cur.nxt.val >= a;
                    cur := cur.nxt;
                end loop;
                tmp := cur.nxt;
                cur.nxt := new node_t'(a, tmp);
            end if;
        end procedure add;

        procedure add(constant a : in integer_vector; min, max : integer) is
        begin
            for i in a'range loop
                if a(i) >= min and a(i) <= max then
                    add(a(i));
                end if;
            end loop;
        end procedure add;

        impure function count return integer is
            variable c   : integer := 0;
            variable cur : node_ptr := head;
        begin
            while cur /= null loop
                c := c + 1;
                cur := cur.nxt;
            end loop;
            return c;
        end function count;

        impure function get(constant idx : in integer := 1) return integer is
            variable cur : node_ptr := head;
        begin
            for i in 2 to idx loop
                cur := cur.nxt;
            end loop;
            return cur.val;
        end function get;

        impure function check_flag(constant v : in integer) return integer is
        begin
            if v >= MIN_VAL then
                return v + 1;
            end if;
            return -1;
        end function check_flag;
    end protected body list_pt;

    type rng_pt is protected body
        variable mode : dist_t := UNIFORM;
        variable s1   : positive := 11;
        variable s2   : positive := 29;

        procedure set_mode(constant d : in dist_t) is
        begin
            mode := d;
        end procedure set_mode;

        impure function uniform return real is
            variable r : real;
        begin
            ieee.math_real.uniform(s1, s2, r);
            return r;
        end function uniform;

        impure function normal(constant mean, sd : real) return real is
        begin
            return mean + sd * uniform;
        end function normal;

        impure function next_val(constant lo, hi : integer) return integer is
            variable r : real;
        begin
            case mode is
                when UNIFORM =>
                    r := uniform;
                    return lo + integer(r * real(hi - lo));
                when NORMAL =>
                    return integer(normal(real(lo), real(hi - lo)));
            end case;
        end function next_val;

        impure function weighted_sum(constant tbl : pair_arr_t) return integer is
            variable acc : integer := 0;
        begin
            for i in tbl'range loop
                acc := acc + tbl(i).val * tbl(i).weight;
            end loop;
            return acc;
        end function weighted_sum;

        impure function pick_overload(constant x : integer) return integer is
        begin
            return pick_overload((1 => x));
        end function pick_overload;

        impure function pick_overload(constant x : integer_vector) return integer is
        begin
            return x(x'low) * 2;
        end function pick_overload;
    end protected body rng_pt;

    type store_pt is protected body
        constant INIT_SIZE : integer := 4;
        variable arr_ptr   : store_arr_ptr_t := null;

        procedure init_store(constant n : in integer) is
        begin
            if arr_ptr = null then
                arr_ptr := new store_arr_t(0 to n - 1);
            end if;
            assert n >= INIT_SIZE report "Expected >= INIT_SIZE" severity failure;
        end procedure init_store;

        procedure set_entry(constant idx, va, vb, vc : in integer) is
        begin
            arr_ptr(idx) := new store_rec_t;
            arr_ptr(idx).a := va;
            arr_ptr(idx).b := vb;
            arr_ptr(idx).c := vc;
        end procedure set_entry;

        impure function get_sum(constant idx : in integer) return integer is
        begin
            return arr_ptr(idx).a + arr_ptr(idx).b + arr_ptr(idx).c;
        end function get_sum;
    end protected body store_pt;

    function sum_with_alias(a : integer_vector) return integer is
        alias a_norm : integer_vector(1 to a'length) is a;
        variable acc : integer := 0;
    begin
        for i in a_norm'range loop
            acc := acc + a_norm(i);
        end loop;
        return acc;
    end function sum_with_alias;

    function pkg_weighted_sum(tbl : pair_arr_t) return integer is
        variable acc : integer := 0;
    begin
        for i in tbl'range loop
            acc := acc + tbl(i).val * tbl(i).weight;
        end loop;
        return acc;
    end function pkg_weighted_sum;

    function fmt_int(i : integer) return string is
    begin
        return std.standard.to_string(i);
    end function fmt_int;
end package body osvvm_pat_pkg;

context osvvm_pat_ctx is
    library work;
    use work.osvvm_pat_res_pkg.all;
    use work.osvvm_pat_pkg.all;
end context osvvm_pat_ctx;

context work.osvvm_pat_ctx;
library ieee;
use ieee.std_logic_1164.all;

entity test_osvvm_patterns is
end entity test_osvvm_patterns;

architecture sim of test_osvvm_patterns is
    shared variable g_store : store_pt;
    shared variable g_rng   : rng_pt;

    function test_local_list(lo, hi : integer; excl : integer_vector) return integer is
        variable lst : list_pt;
        variable acc : integer := 0;
    begin
        lst.add(excl, lo, hi);
        assert lst.count = 3 report "Expected 3 filtered items" severity failure;
        for i in 1 to lst.count loop
            acc := acc + lst.get(i);
        end loop;
        assert lst.check_flag(5) = 6 report "check_flag mismatch" severity failure;
        return acc;
    end function test_local_list;

    constant EXCL_CONST : integer_vector(0 to 4) := (1, 3, 5, 7, 12);
begin
    main : process
        variable id_r : id_rec_t;
        variable r1   : real;
        variable r2   : real;
        variable s    : integer;
        variable ws   : integer;
        variable ov    : integer;
        variable rm    : real := real'right;
    begin
        -- 1. Overloaded resolved / resolved_max subtypes & record compatibility
        id_r := make_id(7);
        assert id_r.id = 7 report "id_rec_t mismatch" severity failure;

        -- 2. Local protected body types, parameter 'min', unqualified sibling calls
        s := test_local_list(2, 9, EXCL_CONST);
        assert s = 15 report "Filtered sorted list sum mismatch: " & fmt_int(s) severity failure;

        -- 3. Enum vs nullary/multi-arg overloading + math_real.uniform seed writeback
        g_rng.set_mode(UNIFORM);
        r1 := g_rng.uniform;
        r2 := g_rng.uniform;
        assert r1 /= r2 report "uniform seed did not advance" severity failure;
        g_rng.set_mode(NORMAL);
        assert g_rng.next_val(10, 20) >= 10 report "normal branch failed" severity failure;

        -- 4. Positional record aggregate inside record array
        ws := pkg_weighted_sum(((1, 7), (3, 2), (5, 1)));
        assert ws = 18 report "weighted_sum mismatch: " & fmt_int(ws) severity failure;

        -- 5. Single-element named aggregate overload selection
        ov := g_rng.pick_overload(21);
        assert ov = 42 report "pick_overload mismatch: " & fmt_int(ov) severity failure;

        -- 6. Static-target alias
        assert sum_with_alias(EXCL_CONST) = 28 report "sum_with_alias mismatch" severity failure;

        -- 7. Access-to-array-of-records + global write inside subprogram
        g_store.init_store(4);
        g_store.set_entry(0, 10, 20, 30);
        g_store.set_entry(2, 1, 2, 3);
        assert g_store.get_sum(0) = 60 report "store(0) sum mismatch" severity failure;
        assert g_store.get_sum(2) = 6 report "store(2) sum mismatch" severity failure;

        -- 8. Lexicographic string ordering
        assert "2026.01" >= "2024" report "lex >= failed" severity failure;
        assert "2023" < "2024" report "lex < failed" severity failure;

        -- 9. Qualified std.standard.to_string & real'right
        assert fmt_int(42) = "42" report "std.standard.to_string failed" severity failure;
        assert rm > 1.0e300 report "real'right failed" severity failure;

        report "PASSED: test_osvvm_patterns" severity note;
        wait;
    end process main;
end architecture sim;
