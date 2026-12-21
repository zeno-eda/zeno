library ieee;
use ieee.std_logic_1164.all;
use std.textio.all;
use ieee.std_logic_textio.all;

-- Regression test covering patterns from OSVVM AlertLog_Demo_*:
--   1. Inlining a procedure compiled lazily inside a function must not
--      clobber formal parameter 0 (buf in nested TextIO writeline wrapper).
--   2. Concatenation of an unnamed string literal with a typed string call
--      must prefer std.textio.write(line, string) over std_logic_textio.write.
--   3. Package subprogram aliases declared before the target body must resolve
--      to the elaborated body (not the header stub).
--   4. Shared-variable protected-body initializers in a package body must see
--      subprogram bodies defined later in the same package body.
--   5. Transitive call-stack memory estimation must prevent dynamic call
--      frames from overlapping across concurrent processes.
package alertlog_demo_pat_pkg is
    function forward_sum(a, b : integer) return integer;
    procedure set_tag(v : integer);
    alias set_tag_alias is set_tag [integer];
    impure function get_tag return integer;
    impure function get_init_sum return integer;
    procedure deep_call(x : integer; res : out integer);
end package alertlog_demo_pat_pkg;

package body alertlog_demo_pat_pkg is
    type state_pt is protected
        impure function init_fn return integer;
        procedure put_tag(v : integer);
        impure function read_tag return integer;
    end protected state_pt;

    type state_pt is protected body
        variable tag_v : integer := 0;

        impure function init_fn return integer is
        begin
            return forward_sum(17, 25);
        end function init_fn;

        constant INIT_SUM : integer := init_fn;

        procedure put_tag(v : integer) is
        begin
            tag_v := v;
        end procedure put_tag;

        impure function read_tag return integer is
        begin
            return tag_v;
        end function read_tag;
    end protected body state_pt;

    -- Declared before forward_sum and set_tag bodies below.
    shared variable g_state : state_pt;

    function forward_sum(a, b : integer) return integer is
    begin
        return a + b;
    end function forward_sum;

    procedure set_tag(v : integer) is
    begin
        g_state.put_tag(v);
    end procedure set_tag;

    impure function get_tag return integer is
    begin
        return g_state.read_tag;
    end function get_tag;

    impure function get_init_sum return integer is
    begin
        return forward_sum(20, 22);
    end function get_init_sum;

    -- Deep call chain with large local arrays to exercise transitive stack sizing.
    procedure leaf_big(x : integer; res : out integer) is
        variable buf : integer_vector(0 to 63) := (others => 0);
    begin
        for i in 0 to 63 loop
            buf(i) := x + i;
        end loop;
        res := buf(0) + buf(63);
    end procedure leaf_big;

    procedure mid_big(x : integer; res : out integer) is
        variable tmp : integer_vector(0 to 31) := (others => 0);
        variable r   : integer := 0;
    begin
        tmp(0) := x;
        leaf_big(tmp(0), r);
        res := r;
    end procedure mid_big;

    procedure deep_call(x : integer; res : out integer) is
    begin
        mid_big(x, res);
    end procedure deep_call;
end package body alertlog_demo_pat_pkg;

library ieee;
use ieee.std_logic_1164.all;
use std.textio.all;
use ieee.std_logic_textio.all;
use work.alertlog_demo_pat_pkg.all;

entity test_alertlog_demo_patterns is
end entity test_alertlog_demo_patterns;

architecture sim of test_alertlog_demo_patterns is
    function fmt_ns(n : integer) return string is
    begin
        return integer'image(n) & " ns";
    end function fmt_ns;

    procedure emit_line(buf : inout line) is
    begin
        writeline(output, buf);
    end procedure emit_line;

    procedure print_msg(s : string) is
        variable buf : line;
    begin
        write(buf, s);
        emit_line(buf);
    end procedure print_msg;

    function trigger_wl_from_fn(v : integer) return integer is
        variable buf : line;
    begin
        write(buf, "fn " & to_string(v));
        emit_line(buf);
        return v;
    end function trigger_wl_from_fn;

    signal done_p1 : boolean := false;
    signal done_p2 : boolean := false;
begin
    p1 : process
        variable buf : line;
        variable r   : integer := 0;
        variable t   : integer := 0;
    begin
        t := trigger_wl_from_fn(1);
        assert t = 1 report "trigger_wl_from_fn mismatch" severity failure;

        write(buf, "  Total = " & to_string(35));
        write(buf, " at " & fmt_ns(131));
        assert buf.all = "  Total = 35 at 131 ns"
            report "write overload mismatch: " & buf.all severity failure;
        emit_line(buf);

        print_msg("print_msg ok");

        set_tag_alias(99);
        assert get_tag = 99 report "subprogram alias update failed" severity failure;
        assert get_init_sum = 42 report "forward_sum mismatch" severity failure;

        deep_call(10, r);
        assert r = 83 report "p1 deep_call mismatch: " & integer'image(r) severity failure;

        done_p1 <= true;
        wait;
    end process p1;

    p2 : process
        variable r : integer := 0;
    begin
        deep_call(20, r);
        assert r = 103 report "p2 deep_call mismatch: " & integer'image(r) severity failure;
        done_p2 <= true;
        wait;
    end process p2;

    checker : process
    begin
        wait until done_p1 and done_p2;
        report "PASSED: test_alertlog_demo_patterns";
        std.env.stop(0);
    end process checker;
end architecture sim;
