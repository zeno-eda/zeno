-- test_ams_domain_constants.vhd
library ieee;
use ieee.fundamental_constants.all;

entity test_ams_domain_constants is
end entity;

architecture sim of test_ams_domain_constants is
    quantity v_th : real := 0.0;
begin
    -- Thermal voltage at 300 K: k * T / q ~ 25.85 mV
    v_th == (PHYS_K * 300.0) / PHYS_Q;

    process
    begin
        -- Initially in quiescent_domain before operating point completes
        assert domain = quiescent_domain
            report "FAIL: initial domain should be quiescent_domain"
            severity error;

        -- Wait for transition to time_domain
        wait on domain;
        assert domain = time_domain
            report "FAIL: domain did not transition to time_domain"
            severity error;

        assert abs(v_th - 0.02585) < 0.001
            report "FAIL: thermal voltage from fundamental_constants mismatch"
            severity error;

        assert abs(PHYS_CTOK - 273.15) < 0.01
            report "FAIL: PHYS_CTOK mismatch"
            severity error;

        report "PASSED: VHDL-AMS domain signal and fundamental_constants";
        wait;
    end process;
end architecture;
