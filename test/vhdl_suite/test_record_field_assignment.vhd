-- test_record_field_assignment.vhd
-- Verifies record field-level updates and preservation across delta cycles and simulation time.
-- Guards against regressions where assigning an individual record field overwrites untouched fields.

entity test_record_field_assignment is
end entity test_record_field_assignment;

architecture sim of test_record_field_assignment is
    type sub_rec_t is record
        sub1 : integer;
        sub2 : integer;
    end record sub_rec_t;

    type top_rec_t is record
        f1  : integer;
        f2  : integer;
        sub : sub_rec_t;
    end record top_rec_t;

    signal r : top_rec_t := (
        f1 => 10,
        f2 => 20,
        sub => (sub1 => 100, sub2 => 200)
    );
begin
    process
    begin
        -- Initial state check
        wait for 1 ns;
        assert r.f1 = 10 report "FAILED: Init r.f1" severity failure;
        assert r.f2 = 20 report "FAILED: Init r.f2" severity failure;
        assert r.sub.sub1 = 100 report "FAILED: Init r.sub.sub1" severity failure;
        assert r.sub.sub2 = 200 report "FAILED: Init r.sub.sub2" severity failure;

        -- Step 1: Update only f1
        r.f1 <= 11;
        wait for 1 ns;
        assert r.f1 = 11 report "FAILED: Step 1 r.f1" severity failure;
        assert r.f2 = 20 report "FAILED: Step 1 r.f2 preserved" severity failure;
        assert r.sub.sub1 = 100 report "FAILED: Step 1 r.sub.sub1 preserved" severity failure;
        assert r.sub.sub2 = 200 report "FAILED: Step 1 r.sub.sub2 preserved" severity failure;

        -- Step 2: Update only nested sub.sub2
        r.sub.sub2 <= 222;
        wait for 1 ns;
        assert r.f1 = 11 report "FAILED: Step 2 r.f1 preserved" severity failure;
        assert r.f2 = 20 report "FAILED: Step 2 r.f2 preserved" severity failure;
        assert r.sub.sub1 = 100 report "FAILED: Step 2 r.sub.sub1 preserved" severity failure;
        assert r.sub.sub2 = 222 report "FAILED: Step 2 r.sub.sub2" severity failure;

        -- Step 3: Update only f2
        r.f2 <= 99;
        wait for 1 ns;
        assert r.f1 = 11 report "FAILED: Step 3 r.f1 preserved" severity failure;
        assert r.f2 = 99 report "FAILED: Step 3 r.f2" severity failure;
        assert r.sub.sub1 = 100 report "FAILED: Step 3 r.sub.sub1 preserved" severity failure;
        assert r.sub.sub2 = 222 report "FAILED: Step 3 r.sub.sub2 preserved" severity failure;

        -- Step 4: Multiple updates in loop
        for i in 1 to 5 loop
            r.f1 <= 100 + i;
            wait for 1 ns;
            assert r.f1 = 100 + i report "FAILED: Loop r.f1" severity failure;
            assert r.f2 = 99 report "FAILED: Loop r.f2 preserved" severity failure;
            assert r.sub.sub1 = 100 report "FAILED: Loop r.sub.sub1 preserved" severity failure;
            assert r.sub.sub2 = 222 report "FAILED: Loop r.sub.sub2 preserved" severity failure;
        end loop;

        report "PASSED: test_record_field_assignment";
        wait;
    end process;
end architecture sim;
