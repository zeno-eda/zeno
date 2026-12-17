-- test_sensitivity.vhd
-- Verifies process sensitivity lists.
entity test_sensitivity is
end entity;

architecture sim of test_sensitivity is
    signal a : integer := 0;
    signal b : integer := 0;
    signal count : integer := 0;
begin
    process(a)
    begin
        count <= count + 1;
    end process;

    process
    begin
        a <= 1;
        wait for 10 fs;
        b <= 1;
        wait for 10 fs;
        -- count should be 2 (initial activation + change to a)
        assert count = 2 report "FAILED: Process sensitivity" severity error;
        report "PASSED: Process sensitivity";
        wait;
    end process;
end architecture;
