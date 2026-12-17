-- test_ams_flyback_converter.vhd
-- Stresses fast switching transients, inductive flyback voltage spikes (L*dI/dt),
-- freewheeling diode clamping, and closed-loop 'above threshold detection.
library ieee;
use ieee.electrical_systems.all;

entity test_ams_flyback_converter is
end entity;

architecture sim of test_ams_flyback_converter is
    terminal p_in, p_sw, p_out : electrical;

    -- Digital switch gate drive
    signal gate : bit := '1';
    signal flyback_detected : boolean := false;

    -- Branch quantities
    quantity v_in across i_in through p_in to ground;
    quantity v_l across i_l through p_in to p_sw;
    quantity v_sw across i_sw through p_sw to ground;
    quantity v_d across i_d through p_sw to p_out;
    quantity v_out across i_out through p_out to ground;

    constant L_val : real := 1.0e-7;   -- 100 nH inductor
    constant C_out : real := 1.0e-11;  -- 10 pF clamp capacitor
begin
    -- 5 V DC power input
    v_in == 5.0;

    -- Inductor constitutive law: V_L = L * dI_L/dt
    v_l == L_val * i_l'dot;

    -- Switch: 0.5 Ohm ON-state, 100 kOhm OFF-state
    if gate = '1' use
        v_sw == i_sw * 0.5;
    else use
        v_sw == i_sw * 100.0e3;
    end use;

    -- Clamping diode: forward conduction when V_sw > V_out
    -- V_d = V_sw - V_out; when V_d > 0.7 V, conducts heavily
    v_d == 0.05 * (i_d * 10.0 + 1.0) when i_d > 0.001 else i_d * 1.0e6;

    -- Clamp output capacitor with bleeder load: 10 pF in parallel with 1 kOhm
    i_out == C_out * v_out'dot + v_out / 1000.0;

    -- Comparator: detect flyback voltage spike above 8.0 V
    flyback_detected <= v_sw'above(8.0);

    -- Digital control process
    process
    begin
        -- 1. Inductor charging phase for 20 ns with gate = '1'
        wait for 20 ns;
        -- i_l should have ramped up to ~1.0 A (5 V * 20 ns / 100 nH)
        assert i_l > 0.7 and i_l < 1.2
            report "FAIL: inductor charging current out of expected range" severity error;
        assert v_sw < 1.0
            report "FAIL: switch ON voltage too high" severity error;

        -- 2. Turn switch OFF: causes immediate inductive flyback spike
        gate <= '0';
        wait for 2 ns;

        -- Inductor current forces V_sw above 8.0 V, triggering comparator
        assert flyback_detected
            report "FAIL: flyback voltage spike not detected" severity error;
        assert v_sw > 8.0
            report "FAIL: switch flyback voltage did not spike" severity error;

        -- 3. Output capacitor absorbs energy: v_out rises
        wait for 5 ns;
        assert v_out > 2.0
            report "FAIL: clamp output voltage did not charge during flyback" severity error;
        wait for 25 ns;
        assert v_out > 0.5
            report "FAIL: clamp output voltage did not retain charge" severity error;

        report "PASSED: VHDL-AMS inductive flyback converter with mixed-signal clamping";
        wait;
    end process;
end architecture;
