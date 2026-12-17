-- test_arrays_and_records.vhd
-- Verifies arrays and records memory handling.
entity test_arrays_and_records is
end entity;

architecture sim of test_arrays_and_records is
    type rec is record
        f1 : integer;
        f2 : integer;
    end record;
    signal arr : integer_vector(0 to 1) := (0, 0);
    signal r : rec := (0, 0);
begin
    process
    begin
        arr(0) <= 5;
        arr(1) <= 10;
        r.f1 <= 1;
        r.f2 <= 2;
        wait for 0 fs;
        assert arr(0) = 5 report "FAILED: Array(0)" severity error;
        assert arr(1) = 10 report "FAILED: Array(1)" severity error;
        assert r.f1 = 1 report "FAILED: Record(f1)" severity error;
        assert r.f2 = 2 report "FAILED: Record(f2)" severity error;
        report "PASSED: Arrays and records";
        wait;
    end process;
end architecture;
