library ieee;
use ieee.std_logic_1164.all;

-- Regression test for two OSVVM C-backend issues:
--   1. Calling a protected-type method with a static actual whose formal name
--      (`id`) matches a parameter in a caller subprogram must not bind to the
--      caller's negative stack slot (`msg : string`) via stale neEnv entries.
--   2. An untaken branch with a huge static-range heap allocation
--      (`new ptr_arr_t(0 to (2**30-1) + 2**30)`) must emit O(1) InitArray IR
--      instead of materializing a giant VArray constant in C emission / dasm.
package c_osvvm_reg_pkg is
    constant DEFAULT_ID : integer := 1;

    procedure report_id(id : integer; msg : string);
    procedure report_msg(msg : string);
    impure function alloc_demo(width : integer) return integer;
end package c_osvvm_reg_pkg;

package body c_osvvm_reg_pkg is
    type int_ptr is access integer;
    type ptr_arr_t is array (integer range <>) of int_ptr;
    type ptr_arr_ptr is access ptr_arr_t;

    type logger_pt is protected
        impure function check_id(id : integer) return integer;
        procedure log_id(id : integer; msg : string);
        impure function get_last_id return integer;
        impure function get_count return integer;
    end protected logger_pt;

    type logger_pt is protected body
        variable num_ids : integer := 3;
        variable last_id : integer := -1;
        variable count   : integer := 0;

        impure function check_id(id : integer) return integer is
        begin
            if id < 0 or id > num_ids then
                report_msg("invalid id");
                return DEFAULT_ID;
            else
                return id;
            end if;
        end function check_id;

        procedure log_id(id : integer; msg : string) is
            variable local_id : integer := 0;
        begin
            local_id := check_id(id);
            last_id  := local_id;
            count    := count + 1;
            if msg'length = 0 then
                last_id := -2;
            end if;
        end procedure log_id;

        impure function get_last_id return integer is
        begin
            return last_id;
        end function get_last_id;

        impure function get_count return integer is
        begin
            return count;
        end function get_count;
    end protected body logger_pt;

    shared variable g_logger : logger_pt;

    procedure report_id(id : integer; msg : string) is
    begin
        g_logger.log_id(id, msg);
    end procedure report_id;

    procedure report_msg(msg : string) is
    begin
        g_logger.log_id(DEFAULT_ID, msg);
    end procedure report_msg;

    impure function alloc_demo(width : integer) return integer is
        variable arr : ptr_arr_ptr := null;
    begin
        if width < 31 then
            arr := new ptr_arr_t(0 to 2**width - 1);
        else
            arr := new ptr_arr_t(0 to (2**30 - 1) + 2**30);
        end if;
        return arr.all'length;
    end function alloc_demo;
end package body c_osvvm_reg_pkg;

library ieee;
use ieee.std_logic_1164.all;
use work.c_osvvm_reg_pkg.all;

entity test_c_backend_osvvm_regressions is
end entity test_c_backend_osvvm_regressions;

architecture sim of test_c_backend_osvvm_regressions is
begin
    main : process
        variable n : integer;
    begin
        -- Call report_id first so `id` occupies caller slot -1 if leaked.
        report_id(2, "hello");
        report_msg("world");
        n := alloc_demo(4);
        assert n = 16
            report "expected 16 allocated slots, got " & integer'image(n)
            severity failure;
        report "PASSED: test_c_backend_osvvm_regressions";
        std.env.stop(0);
    end process main;
end architecture sim;
