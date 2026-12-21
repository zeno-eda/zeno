library ieee;
use ieee.std_logic_1164.all;

entity test_osvvm_coverage_patterns is
end entity test_osvvm_coverage_patterns;

architecture sim of test_osvvm_coverage_patterns is
    type range_rec_t is record
        lo : integer;
        hi : integer;
    end record;

    type range_arr_t is array (integer range <>) of range_rec_t;
    type range_arr_ptr_t is access range_arr_t;

    type bin_rec_t is record
        val   : range_arr_t(1 to 1);
        count : integer;
    end record;
    type bin_arr_t is array (natural range <>) of bin_rec_t;

    type stored_bin_t is record
        val_ptr : range_arr_ptr_t;
        count   : integer;
        goal    : integer;
    end record;
    type stored_bin_arr_t is array (natural range <>) of stored_bin_t;
    type stored_bin_arr_ptr_t is access stored_bin_arr_t;

    type store_t is record
        bins     : stored_bin_arr_ptr_t;
        num_bins : integer;
    end record;

    type store_pt_t is protected
        procedure init(cap : integer);
        procedure add_range(lo, hi, goal : integer);
        procedure hit(x : integer);
        impure function get_hit_count return integer;
        impure function get_total_goal return integer;
        impure function check_init_flag return boolean;
    end protected;

    type store_pt_t is protected body
        constant INIT_ID : integer := 999999;
        variable cur_id  : integer := INIT_ID;
        variable st      : store_t := (bins => null, num_bins => 0);

        impure function next_id return integer is
        begin
            return 1;
        end function;

        procedure check_initialized is
        begin
            assert cur_id /= INIT_ID
                report "ERROR: cur_id not initialized"
                severity failure;
        end procedure;

        procedure init(cap : integer) is
        begin
            if cur_id = INIT_ID then
                cur_id := next_id;
            else
                check_initialized;
            end if;
            st.bins := new stored_bin_arr_t(1 to cap);
            st.num_bins := 0;
        end procedure;

        procedure store_one(r : range_arr_t; goal : integer) is
        begin
            st.num_bins := st.num_bins + 1;
            -- Exercises nested access-array-of-record field store AND
            -- packing constrained SoA record array into unconstrained access cell.
            st.bins.all(st.num_bins).val_ptr := new range_arr_t'(r);
            st.bins.all(st.num_bins).count := 0;
            st.bins.all(st.num_bins).goal := goal;
        end procedure;

        procedure add_range(lo, hi, goal : integer) is
            variable tmp : bin_arr_t(1 to 1);
            variable i   : integer;
        begin
            check_initialized;
            i := lo;
            while i <= hi loop
                -- Exercises named constrained SoA record-array aggregate.
                tmp(1) := (
                    val   => (1 => (i, i)),
                    count => 0
                );
                store_one(tmp(1).val, goal);
                i := i + 1;
            end loop;
        end procedure;

        function in_range(x : integer; r : range_arr_t) return boolean is
        begin
            for j in r'range loop
                if x >= r(j).lo and x <= r(j).hi then
                    return true;
                end if;
            end loop;
            return false;
        end function;

        procedure hit(x : integer) is
        begin
            check_initialized;
            for i in 1 to st.num_bins loop
                if in_range(x, st.bins.all(i).val_ptr.all) then
                    st.bins.all(i).count := st.bins.all(i).count + 1;
                end if;
            end loop;
        end procedure;

        impure function get_hit_count return integer is
            variable total : integer := 0;
        begin
            check_initialized;
            for i in 1 to st.num_bins loop
                total := total + st.bins.all(i).count;
            end loop;
            return total;
        end function;

        impure function get_total_goal return integer is
            variable total : integer := 0;
        begin
            check_initialized;
            for i in 1 to st.num_bins loop
                total := total + st.bins.all(i).goal;
            end loop;
            return total;
        end function;

        impure function check_init_flag return boolean is
        begin
            return cur_id /= INIT_ID;
        end function;
    end protected body;
begin
    main : process
        variable store : store_pt_t;
    begin
        store.init(8);
        assert store.check_init_flag
            report "ERROR: init flag should be true"
            severity failure;
        store.add_range(10, 13, 1);
        for v in 10 to 13 loop
            store.hit(v);
        end loop;
        assert store.get_hit_count = 4
            report "ERROR: expected 4 hits, got " & integer'image(store.get_hit_count)
            severity failure;
        assert store.get_total_goal = 4
            report "ERROR: expected goal 4, got " & integer'image(store.get_total_goal)
            severity failure;
        report "PASSED: test_osvvm_coverage_patterns";
        wait;
    end process main;
end architecture sim;
