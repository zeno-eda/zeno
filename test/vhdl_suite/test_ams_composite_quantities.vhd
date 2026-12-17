-- test_ams_composite_quantities.vhd
entity test_ams_composite_quantities is
end entity;

architecture sim of test_ams_composite_quantities is
    type pair_rec is record
        a : real;
        b : real;
    end record;

    quantity q_vec : real_vector(0 to 1) := (0 => 0.0, 1 => 0.0);
    quantity q_target : real_vector(0 to 1) := (0 => 3.5, 1 => -7.25);

    quantity r_lhs : pair_rec := (a => 0.0, b => 0.0);
    quantity r_rhs : pair_rec := (a => 12.0, b => 24.0);
begin
    -- Composite array simultaneous equation
    q_vec == q_target;
    q_target(0) == 3.5;
    q_target(1) == -7.25;

    -- Composite record simultaneous equation
    r_lhs == r_rhs;
    r_rhs.a == 12.0;
    r_rhs.b == 24.0;

    process
    begin
        wait for 10 fs;
        assert abs(q_vec(0) - 3.5) < 0.05 and abs(q_vec(1) - (-7.25)) < 0.05
            report "FAIL: array quantity simultaneous equation mismatch"
            severity error;
        assert abs(r_lhs.a - 12.0) < 0.05 and abs(r_lhs.b - 24.0) < 0.05
            report "FAIL: record quantity simultaneous equation mismatch"
            severity error;

        report "PASSED: VHDL-AMS composite array and record quantities";
        wait;
    end process;
end architecture;
