-- Regression tests for:
--   1. Package import not clobbering overloaded enum literals (AlertType
--      FAILURE/ERROR/WARNING vs std.standard.severity_level) and array-index
--      expected-type propagation.
--   2. Untyped character literal relational comparisons ('A' < 'a', etc.).

package enum_alert_pkg is
    type my_alert_t is (failure, error, warning);
    type my_count_t is array (my_alert_t) of integer;
end package;

package enum_unrelated_pkg is
    constant unrelated_val : integer := 7;
end package;

use work.enum_alert_pkg.all;
use work.enum_unrelated_pkg.all;

entity test_enum_shadow_and_char_cmp is
end entity;

architecture sim of test_enum_shadow_and_char_cmp is
begin
    main : process
        variable counts : my_count_t := (11, 22, 33);
    begin
        -- 1. Overloaded enum literals must not be clobbered by later use clauses.
        assert counts(failure) = 11
            report "counts(failure) /= 11: " & to_string(counts(failure))
            severity failure;
        assert counts(error) = 22
            report "counts(error) /= 22: " & to_string(counts(error))
            severity failure;
        assert counts(warning) = 33
            report "counts(warning) /= 33: " & to_string(counts(warning))
            severity failure;
        assert my_alert_t'pos(failure) = 0
            report "my_alert_t'pos(failure) /= 0"
            severity failure;
        assert unrelated_val = 7
            report "unrelated_val /= 7"
            severity failure;

        -- 2. Untyped character literal relational comparisons.
        assert 'A' < 'a'
            report "'A' < 'a' failed"
            severity failure;
        assert 'a' > 'A'
            report "'a' > 'A' failed"
            severity failure;
        assert 'A' <= 'A'
            report "'A' <= 'A' failed"
            severity failure;
        assert 'Z' >= 'A'
            report "'Z' >= 'A' failed"
            severity failure;
        assert 'A' = 'A'
            report "'A' = 'A' failed"
            severity failure;
        assert 'A' /= 'a'
            report "'A' /= 'a' failed"
            severity failure;
        assert not ('a' < 'A')
            report "not ('a' < 'A') failed"
            severity failure;

        report "PASSED: test_enum_shadow_and_char_cmp";
        std.env.stop(0);
    end process;
end architecture;
