-- test_alias.vhd
-- Verifies alias declarations for signals and record fields.
entity test_alias is
end entity;

architecture sim of test_alias is
    signal count   : integer := 0;
    signal val_a   : integer := 10;
    signal val_b   : integer := 20;

    -- Simple signal alias
    alias counter  : integer is count;

    -- Alias for another signal
    alias a_copy   : integer is val_a;
begin
    process
    begin
        -- Alias acts as another name for the same signal
        assert counter = 0 report "FAIL: alias initial" severity error;
        count <= 5;
        wait for 0 fs;
        assert counter = 5 report "FAIL: alias after write to original" severity error;

        -- Writing through alias updates original
        counter <= 42;
        wait for 0 fs;
        assert count = 42   report "FAIL: count after alias write" severity error;
        assert counter = 42 report "FAIL: alias self-consistent" severity error;

        -- Alias of another signal, read
        assert a_copy = 10 report "FAIL: a_copy initial" severity error;
        val_a <= 99;
        wait for 0 fs;
        assert a_copy = 99  report "FAIL: a_copy after write" severity error;

        -- Sum through aliases
        counter <= a_copy + val_b;
        wait for 0 fs;
        assert count = 119  report "FAIL: sum through aliases" severity error;

        report "PASSED: Alias declarations";
        wait;
    end process;
end architecture;
