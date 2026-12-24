-- Regression tests for:
--   1. AST.Concat stripping fixed LHS range (TextUtilPkg.RemoveCrLf pattern).
--   2. concatValues preserving ASCII text when concatenated with "0"/"1".
--   3. std.env.to_string(real, digits).
--   4. Protected-method actuals evaluated in caller's subprogram scope rather
--      than shadowed by callee sibling methods (CoveragePkg.WriteCovYaml).

package pt_scope_pkg is
    type store_t is protected
        impure function get_val return integer;
        procedure record_val (v : integer);
        impure function saved_val return integer;
    end protected;

    impure function get_val return integer;
    function test_pt_actual_scope return integer;
end package;

package body pt_scope_pkg is
    type store_t is protected body
        variable saved : integer := 0;

        impure function get_val return integer is
        begin
            return 999;
        end function;

        procedure record_val (v : integer) is
        begin
            saved := v;
        end procedure;

        impure function saved_val return integer is
        begin
            return saved;
        end function;
    end protected body;

    shared variable store : store_t;

    impure function get_val return integer is
    begin
        return 42;
    end function;

    function test_pt_actual_scope return integer is
    begin
        store.record_val(get_val);
        return store.saved_val;
    end function;
end package body;

use work.pt_scope_pkg.all;

entity test_osvvm_final_regressions is
end entity;

architecture sim of test_osvvm_final_regressions is
    procedure remove_crlf (s : string; variable len : out integer) is
        alias a : string (1 to s'length) is s;
    begin
        len := 0;
        for i in a'reverse_range loop
            if not (a(i) = CR or a(i) = LF) then
                len := i;
                exit;
            end if;
        end loop;
    end procedure;

    function remove_crlf (s : string) return string is
        alias a : string (1 to s'length) is s;
        variable len : integer := 0;
    begin
        remove_crlf(a, len);
        return a(1 to len);
    end function;

    function pick_flag (b : boolean; a, c : string) return string is
    begin
        if b then
            return a;
        else
            return c;
        end if;
    end function;
begin
    main : process
        variable msg : string(1 to 18);
    begin
        -- 1. Concat result must not bake in LHS fixed range (length 2 vs 5).
        assert remove_crlf("abc" & CR & LF) = "abc"
            report "remove_crlf trailing failed"
            severity failure;
        assert remove_crlf("ab" & CR & LF & "c") = "ab" & CR & LF & "c"
            report "remove_crlf interior failed"
            severity failure;

        -- 2. Concatenating ASCII text with "0" must keep text intact.
        msg := "  WritePassFail: " & pick_flag(false, "1", "0");
        assert msg = "  WritePassFail: 0"
            report "concat text+0 failed: " & msg
            severity failure;

        -- 3. to_string(real, digits) (std.standard / std.env).
        assert to_string(3.14159, 2) = "3.14"
            report "to_string(real,2) failed: " & to_string(3.14159, 2)
            severity failure;
        assert std.env.to_string(3.14159, 2) = "3.14"
            report "std.env.to_string(real,2) failed: " & std.env.to_string(3.14159, 2)
            severity failure;

        -- 4. Protected-method call actuals resolve in caller scope.
        assert test_pt_actual_scope = 42
            report "pt actual scope failed"
            severity failure;

        report "PASSED: test_osvvm_final_regressions";
        std.env.stop(0);
    end process;
end architecture;
