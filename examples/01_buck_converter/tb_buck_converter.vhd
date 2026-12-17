-- =============================================================================
-- File: tb_buck_converter.vhd
-- Description: Self-checking testbench for synchronous buck converter.
--
-- Test Phases:
--   Phase 1 (0 to 10 ns): Disabled state. Output remains ~ 0 V.
--   Phase 2 (10 to 100 ns): Converter enabled. Soft-start and regulation to 2.5 V.
--   Phase 3 (100 to 200 ns): Dynamic load step from 0.5 A to 1.0 A.
-- =============================================================================

library ieee;
use ieee.electrical_systems.all;

entity tb_buck_converter is
end entity tb_buck_converter;

architecture testbench of tb_buck_converter is
    -- Terminals for supply and load connections
    terminal p_in, p_out : electrical;

    -- Digital control & monitor signals
    signal enable    : bit := '0';
    signal pgood     : bit;
    signal load_step : bit := '0';

    -- Branch quantities for the input source and dynamic load resistor
    quantity v_supply across i_supply through p_in to ground;
    quantity v_load   across i_load   through p_out to ground;
begin
    -- -------------------------------------------------------------------------
    -- 5.0 V DC Input Power Supply
    -- -------------------------------------------------------------------------
    v_supply == 5.0;

    -- -------------------------------------------------------------------------
    -- Dynamic Switched Load Resistor:
    --   Normal load:    5.0 Ohms (I_out ~ 0.5 A at 2.5 V)
    --   Step load:      2.5 Ohms (I_out ~ 1.0 A at 2.5 V)
    -- -------------------------------------------------------------------------
    if load_step = '1' use
        v_load == i_load * 2.5;
    else use
        v_load == i_load * 5.0;
    end use;

    -- -------------------------------------------------------------------------
    -- Device Under Test (DUT) Instantiation
    -- -------------------------------------------------------------------------
    dut : entity work.buck_converter(behavioral)
        generic map (
            v_target => 2.5,
            l_ind    => 100.0e-9,
            c_cap    => 2.0e-9,
            r_on     => 0.05,
            r_off    => 100.0e3
        )
        port map (
            vin    => p_in,
            vout   => p_out,
            enable => enable,
            pgood  => pgood
        );

    -- -------------------------------------------------------------------------
    -- Verification and Stimulus Sequence
    -- -------------------------------------------------------------------------
    stimulus : process
    begin
        -- Phase 1: Verify disabled state
        wait for 10 ns;
        assert v_load < 0.2
            report "FAIL: Output voltage rose while disabled"
            severity error;

        -- Phase 2: Enable converter and allow it to soft-start and regulate
        enable <= '1';
        wait for 90 ns;
        assert v_load > 2.0 and v_load < 3.0
            report "FAIL: Output voltage out of regulation band"
            severity error;
        assert pgood = '1'
            report "FAIL: Power Good indicator was not asserted"
            severity error;

        -- Phase 3: Apply sudden 2x load step (0.5 A -> 1.0 A)
        load_step <= '1';
        wait for 80 ns;
        assert v_load > 1.8 and v_load < 3.0
            report "FAIL: Output collapsed under 2x dynamic load step"
            severity error;

        report "PASSED: Buck converter startup, regulation, and load-step verified!";
        wait;
    end process;

end architecture testbench;
