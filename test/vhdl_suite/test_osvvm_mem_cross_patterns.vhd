library ieee;
use ieee.std_logic_1164.all;

-- Regression test covering:
--   1. Static evaluation of unconstrained integer'high / integer'low.
--   2. SoA <-> AoS record-array coercion in slice assignment, return, and
--      unconstrained function-call assignment (OSVVM MergeBinVal pattern).
--   3. Protected-method out-parameter writeback and coroutine call
--      BoxVec/UnboxVec writeback for unboxed std_logic_vector out actuals.
entity test_osvvm_mem_cross_patterns is
end entity test_osvvm_mem_cross_patterns;

architecture sim of test_osvvm_mem_cross_patterns is
    function if_else(cond : boolean; a, b : integer) return integer is
    begin
        if cond then
            return a;
        else
            return b;
        end if;
    end function;

    constant INT32_HI   : integer := -1 + 2**30 + 2**30;
    constant IS_32BIT   : boolean := (integer'high = INT32_HI);
    constant WORD_W     : integer := if_else(IS_32BIT, 32, 64);
    constant HALF_W     : integer := WORD_W / 2;
    subtype half_idx_t is integer range 0 to HALF_W - 1;

    type range_rec_t is record
        min_v : integer;
        max_v : integer;
    end record;
    type range_arr_t is array (integer range <>) of range_rec_t;
    type bin_rec_t is record
        bin_val : range_arr_t(1 to 1);
    end record;
    type bin_arr_t is array (integer range <>) of bin_rec_t;

    function mk_bin(lo, hi : integer) return bin_rec_t is
        variable b : bin_rec_t;
    begin
        b.bin_val(1) := (min_v => lo, max_v => hi);
        return b;
    end function;

    function merge_bins(cb : bin_arr_t) return range_arr_t is
        alias acb : bin_arr_t(1 to cb'length) is cb;
        variable res : range_arr_t(acb'range);
    begin
        for i in acb'range loop
            res(i to i) := acb(i).bin_val;
        end loop;
        return res;
    end function;

    function make_constrained_bins(a, b : integer) return range_arr_t is
        variable res : range_arr_t(1 to 2);
    begin
        res(1) := (a, a);
        res(2) := (b, b);
        return res;
    end function;

    procedure dummy_log(x : in integer) is
    begin
        report "dummy " & integer'image(x);
    end procedure;

    type store_pt_t is protected
        procedure read_word(id : in integer; data : out std_logic_vector);
    end protected;

    type store_pt_t is protected body
        procedure read_word(id : in integer; data : out std_logic_vector) is
        begin
            data := (data'range => 'U');
            if id = 99 then
                dummy_log(id);
            else
                data := x"A5";
            end if;
        end procedure;
    end protected body;

    shared variable store : store_pt_t;

    procedure wrap_read_word(id : in integer; data : out std_logic_vector) is
    begin
        store.read_word(id, data);
    end procedure;
begin
    main : process
        variable h      : half_idx_t := HALF_W - 1;
        variable cb     : bin_arr_t(1 to 2);
        variable merged : range_arr_t(1 to 2);
        variable packed : range_arr_t(1 to 2);
        variable data   : std_logic_vector(7 downto 0) := (others => 'L');
    begin
        assert h = 15 report "HALF_W should be 16" severity failure;
        assert IS_32BIT report "integer'high should match INT32_HI" severity failure;

        cb(1) := mk_bin(0, 1);
        cb(2) := mk_bin(2, 3);
        merged := merge_bins(cb);
        assert merged(1).min_v = 0 and merged(1).max_v = 1
            report "merged(1) mismatch" severity failure;
        assert merged(2).min_v = 2 and merged(2).max_v = 3
            report "merged(2) mismatch" severity failure;

        packed := make_constrained_bins(4, 7);
        assert packed(1).min_v = 4 and packed(1).max_v = 4
            report "packed(1) mismatch" severity failure;
        assert packed(2).min_v = 7 and packed(2).max_v = 7
            report "packed(2) mismatch" severity failure;

        wrap_read_word(1, data);
        assert data = x"A5" report "wrap_read_word out param mismatch" severity failure;

        report "PASSED: test_osvvm_mem_cross_patterns";
        std.env.stop(0);
    end process main;
end architecture sim;
