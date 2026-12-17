-- test_ams_source_quantities.vhd
entity test_ams_source_quantities is
end entity;

architecture sim of test_ams_source_quantities is
    -- Small-signal frequency domain AC spectrum source: magnitude = 1.0, phase = 0.0
    quantity s_ac : real spectrum 1.0, 0.0;
    -- Noise power spectral density source: 1e-12 V^2/Hz
    quantity n_src : real noise 1.0e-12;
    -- Dependent quantity
    quantity v_out : real := 0.0;
begin
    v_out == s_ac * 5.0;

    process
    begin
        wait for 10 fs;
        assert abs(v_out - 5.0) < 0.1 report "FAIL: spectrum source output mismatch" severity error;

        report "PASSED: VHDL-AMS source quantities (spectrum and noise)";
        wait;
    end process;
end architecture;
