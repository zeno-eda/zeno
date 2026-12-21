-- Regression test for multiple instantiations of a generic package containing
-- a package-body protected type, a shared variable, multi-slot record IDs,
-- qualified procedure calls, and heap-ref slice updates (OSVVM
-- DynamicVectorPkg_* and ScoreboardPkg_* patterns).
library ieee;
use ieee.std_logic_1164.all;

package gp_sv_gen_pkg is
    generic (
        type vector_type is array (type is (<>)) of type is private
    );

    subtype element_type is vector_type'element;

    type handle_t is record
        id_num   : integer;
        copy_num : integer;
    end record handle_t;

    impure function new_id (tag : integer) return handle_t;
    procedure append (h : handle_t; val : element_type);
    procedure prepend (h : handle_t; val : element_type);
    procedure delete_first (h : handle_t);
    impure function get (h : handle_t; idx : natural) return element_type;
    impure function get_count (h : handle_t) return natural;
end package gp_sv_gen_pkg;

package body gp_sv_gen_pkg is
    type slot_array_t is array (natural range <>) of element_type;
    type slot_array_ptr_t is access slot_array_t;

    type iter_t is record
        head  : natural;
        in_use : boolean;
    end record iter_t;
    type iter_array_t is array (positive range <>) of iter_t;
    type iter_ptr_t is access iter_array_t;

    type store_ptype is protected
        impure function is_init (h : handle_t) return boolean;
        impure function new_id (tag : integer) return handle_t;
        procedure append (h : handle_t; val : element_type);
        procedure prepend (h : handle_t; val : element_type);
        procedure delete_first (h : handle_t);
        impure function get (h : handle_t; idx : natural) return element_type;
        impure function get_count (h : handle_t) return natural;
    end protected store_ptype;

    type store_ptype is protected body
        variable data_ptr : slot_array_ptr_t := null;
        variable iters    : iter_ptr_t := null;
        variable tail_idx : natural := 0;
        variable cur_id   : integer := 0;
        variable cur_copy : integer := 0;

        impure function is_init (h : handle_t) return boolean is
        begin
            if h.id_num = cur_id and h.copy_num = cur_copy and iters /= null then
                return iters(h.copy_num).in_use;
            end if;
            return false;
        end function is_init;

        impure function new_id (tag : integer) return handle_t is
            variable res : handle_t;
        begin
            cur_id   := tag;
            cur_copy := 2;
            tail_idx := 0;
            data_ptr := new slot_array_t(0 to 7);
            iters    := new iter_array_t'(1 to 2 => (head => 0, in_use => false));
            iters(cur_copy).in_use := true;
            res.id_num   := cur_id;
            res.copy_num := cur_copy;
            return res;
        end function new_id;

        procedure append (h : handle_t; val : element_type) is
        begin
            assert is_init(h) report "append: invalid handle" severity failure;
            data_ptr(tail_idx) := val;
            tail_idx := tail_idx + 1;
        end procedure append;

        procedure prepend (h : handle_t; val : element_type) is
        begin
            assert is_init(h) report "prepend: invalid handle" severity failure;
            if tail_idx > 0 then
                data_ptr(1 to tail_idx) := data_ptr(0 to tail_idx - 1);
            end if;
            data_ptr(0) := val;
            tail_idx := tail_idx + 1;
        end procedure prepend;

        procedure delete_first (h : handle_t) is
        begin
            assert is_init(h) report "delete_first: invalid handle" severity failure;
            if tail_idx > 1 then
                data_ptr(0 to tail_idx - 2) := data_ptr(1 to tail_idx - 1);
            end if;
            tail_idx := tail_idx - 1;
        end procedure delete_first;

        impure function get (h : handle_t; idx : natural) return element_type is
        begin
            assert is_init(h) report "get: invalid handle" severity failure;
            return data_ptr(idx);
        end function get;

        impure function get_count (h : handle_t) return natural is
        begin
            assert is_init(h) report "get_count: invalid handle" severity failure;
            return tail_idx;
        end function get_count;
    end protected body store_ptype;

    shared variable store : store_ptype;

    impure function new_id (tag : integer) return handle_t is
    begin
        return store.new_id(tag);
    end function new_id;

    procedure append (h : handle_t; val : element_type) is
    begin
        store.append(h, val);
    end procedure append;

    procedure prepend (h : handle_t; val : element_type) is
    begin
        store.prepend(h, val);
    end procedure prepend;

    procedure delete_first (h : handle_t) is
    begin
        store.delete_first(h);
    end procedure delete_first;

    impure function get (h : handle_t; idx : natural) return element_type is
    begin
        return store.get(h, idx);
    end function get;

    impure function get_count (h : handle_t) return natural is
    begin
        return store.get_count(h);
    end function get_count;
end package body gp_sv_gen_pkg;

library ieee;
use ieee.std_logic_1164.all;

package gp_sv_int_pkg is new work.gp_sv_gen_pkg
    generic map (vector_type => integer_vector);

library ieee;
use ieee.std_logic_1164.all;

package gp_sv_slv_pkg is new work.gp_sv_gen_pkg
    generic map (vector_type => std_logic_vector);

library ieee;
use ieee.std_logic_1164.all;
use work.gp_sv_int_pkg;
use work.gp_sv_slv_pkg;

entity test_generic_pkg_shared_var_isolation is
end entity test_generic_pkg_shared_var_isolation;

architecture sim of test_generic_pkg_shared_var_isolation is
    type rec_t is record
        a : integer;
        b : integer;
    end record rec_t;
    type rec_arr_t is array (positive range <>) of rec_t;
    type rec_arr_ptr_t is access rec_arr_t;
begin
    main : process
        variable h_int : work.gp_sv_int_pkg.handle_t;
        variable h_slv : work.gp_sv_slv_pkg.handle_t;
        variable rptr  : rec_arr_ptr_t;
    begin
        -- Distinct instantiations must not share SubprogCacheKey or shared variable
        h_int := work.gp_sv_int_pkg.new_id(1);
        h_slv := work.gp_sv_slv_pkg.new_id(2);

        work.gp_sv_int_pkg.append(h_int, 10);
        work.gp_sv_int_pkg.append(h_int, 20);
        work.gp_sv_int_pkg.prepend(h_int, 5);
        assert work.gp_sv_int_pkg.get_count(h_int) = 3
            report "expected int count 3 after prepend" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 0) = 5
            report "expected int(0) = 5" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 1) = 10
            report "expected int(1) = 10" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 2) = 20
            report "expected int(2) = 20" severity failure;

        work.gp_sv_int_pkg.delete_first(h_int);
        assert work.gp_sv_int_pkg.get_count(h_int) = 2
            report "expected int count 2 after delete" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 0) = 10
            report "expected int(0) = 10 after delete" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 1) = 20
            report "expected int(1) = 20 after delete" severity failure;

        work.gp_sv_slv_pkg.append(h_slv, '1');
        work.gp_sv_slv_pkg.append(h_slv, '0');
        work.gp_sv_slv_pkg.prepend(h_slv, 'Z');
        assert work.gp_sv_slv_pkg.get_count(h_slv) = 3
            report "expected slv count 3" severity failure;
        assert work.gp_sv_slv_pkg.get(h_slv, 0) = 'Z'
            report "expected slv(0) = Z" severity failure;
        assert work.gp_sv_slv_pkg.get(h_slv, 1) = '1'
            report "expected slv(1) = 1" severity failure;
        assert work.gp_sv_slv_pkg.get(h_slv, 2) = '0'
            report "expected slv(2) = 0" severity failure;

        -- Verify int store was unaffected by slv store operations
        assert work.gp_sv_int_pkg.get_count(h_int) = 2
            report "int store corrupted by slv operations" severity failure;
        assert work.gp_sv_int_pkg.get(h_int, 0) = 10
            report "int store element 0 corrupted" severity failure;

        -- Verify StoreSlice on a GC heap ref holding a record array with non-zero lower bound
        rptr := new rec_arr_t(1 to 2);
        rptr(1) := (a => 7, b => 8);
        rptr(2) := (a => 9, b => 10);
        rptr.all(1 to 1) := rptr.all(2 to 2);
        assert rptr(1).a = 9 and rptr(1).b = 10
            report "record array heap-ref slice update failed" severity failure;

        report "PASSED: test_generic_pkg_shared_var_isolation";
        std.env.stop(0);
    end process main;
end architecture sim;
