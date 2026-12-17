-- =============================================================================
-- File: pll.vhd
-- Description: Mixed-Signal Phase-Locked Loop (PLL) / Frequency Synthesizer.
--
-- This model demonstrates:
--   1. Digital Phase-Frequency Detector (PFD) state machine with UP/DOWN pulses.
--   2. Analog Charge Pump (switched current source driven by digital pulses).
--   3. Continuous-time 2nd-order passive Loop Filter (RC network).
--   4. Voltage-Controlled Oscillator (VCO) with continuous charging DAE and
--      hysteretic comparator thresholding.
--   5. Digital feedback frequency divider (closing the mixed-signal loop).
-- =============================================================================

library ieee;
use ieee.electrical_systems.all;

entity pll is
    generic (
        c_lf_val  : real := 10.0e-12;  -- Loop filter capacitor (10 pF)
        r_lf_val  : real := 50.0e3;    -- Loop filter bleed resistor (50 kOhm)
        c_vco_val : real := 0.5e-12    -- VCO timing capacitor (500 fF)
    );
    port (
        signal clk_ref : in  bit;      -- Reference clock input
        signal enable  : in  bit;      -- PLL enable ('1' = active)
        signal clk_out : out bit;      -- Synthesized output clock
        signal locked  : out bit       -- Lock detection status
    );
end entity pll;

architecture behavioral of pll is
    -- Internal electrical terminals for analog loop filter and VCO timing nodes
    terminal p_ctrl : electrical;      -- Control voltage terminal
    terminal p_vco  : electrical;      -- VCO timing capacitor terminal

    -- Internal digital clock and PFD signals
    signal clk_fb    : bit := '0';
    signal clk_vco   : bit := '0';
    signal up        : bit := '0';
    signal down      : bit := '0';
    signal rst_pfd   : bit := '0';
    signal div_cnt   : bit := '0';

    -- VCO hysteretic threshold flags
    signal trip_high : boolean := false;
    signal trip_low  : boolean := false;

    -- Continuous loop filter branch quantities
    quantity v_ctrl across i_ctrl through p_ctrl to ground;
    quantity v_cp   across i_cp   through p_ctrl to ground;

    -- Continuous VCO branch quantities
    quantity v_vco_cap across i_vco_cap through p_vco to ground;
    quantity v_vco_sw  across i_vco_sw  through p_vco to ground;
begin
    -- Connect internal VCO clock to output port
    clk_out <= clk_vco;

    -- -------------------------------------------------------------------------
    -- 1. Phase-Frequency Detector (PFD)
    -- Compares rising edges of clk_ref and clk_fb.
    -- -------------------------------------------------------------------------
    rst_pfd <= '1' when (up = '1' and down = '1') else '0';

    pfd_up_proc : process(clk_ref, rst_pfd, enable)
    begin
        if enable = '0' or rst_pfd = '1' then
            up <= '0';
        elsif clk_ref'event and clk_ref = '1' then
            up <= '1';
        end if;
    end process;

    pfd_dn_proc : process(clk_fb, rst_pfd, enable)
    begin
        if enable = '0' or rst_pfd = '1' then
            down <= '0';
        elsif clk_fb'event and clk_fb = '1' then
            down <= '1';
        end if;
    end process;

    -- -------------------------------------------------------------------------
    -- 2. Switched Charge Pump
    -- Injects current into or extracts current from the loop filter:
    --   UP asserted:   Source +500 uA into loop filter (raises V_ctrl)
    --   DOWN asserted: Sink -500 uA from loop filter (lowers V_ctrl)
    --   Neither:       Tri-state high impedance
    -- -------------------------------------------------------------------------
    if (enable = '1' and up = '1' and down = '0') use
        i_cp == -500.0e-6; -- Into filter node
    elsif (enable = '1' and up = '0' and down = '1') use
        i_cp == 500.0e-6;  -- Out of filter node
    else use
        v_cp == i_cp * 1.0e6; -- 1 MOhm high impedance
    end use;

    -- -------------------------------------------------------------------------
    -- 3. Loop Filter: C_LF || R_LF
    -- -------------------------------------------------------------------------
    i_ctrl == c_lf_val * v_ctrl'dot + (v_ctrl / r_lf_val);

    -- -------------------------------------------------------------------------
    -- 4. Voltage-Controlled Oscillator (VCO)
    -- Timing capacitor constitutive law: i = C * dv/dt
    -- -------------------------------------------------------------------------
    i_vco_cap == c_vco_val * v_vco_cap'dot;

    if (enable = '1' and clk_vco = '0') use
        -- Charging current modulated by control voltage V_ctrl
        i_vco_sw == -1.0 * (v_ctrl * 150.0e-6 + 50.0e-6);
    else use
        -- Rapid discharge path to ground
        v_vco_sw == i_vco_sw * 50.0;
    end use;

    -- Threshold detection: 1.2 V upper trip, 0.3 V lower trip
    trip_high <= v_vco_cap'above(1.2);
    trip_low  <= v_vco_cap'above(0.3);

    vco_latch_proc : process(trip_high, trip_low, enable)
    begin
        if enable = '0' then
            clk_vco <= '0';
        elsif trip_high then
            clk_vco <= '1';
        elsif not trip_low then
            clk_vco <= '0';
        end if;
    end process;

    -- -------------------------------------------------------------------------
    -- 5. Feedback Clock Divider (Divide-by-2)
    -- Closes the loop: target f_vco = 2 * f_ref
    -- -------------------------------------------------------------------------
    div_proc : process(clk_vco, enable)
    begin
        if enable = '0' then
            div_cnt <= '0';
        elsif clk_vco'event and clk_vco = '1' then
            div_cnt <= not div_cnt;
        end if;
    end process;
    clk_fb <= div_cnt;

    -- -------------------------------------------------------------------------
    -- 6. Lock Detection Monitor
    -- Asserts once control voltage enters stable locked operating window
    -- -------------------------------------------------------------------------
    lock_proc : process
    begin
        wait until v_ctrl'above(0.2);
        locked <= '1';
        wait;
    end process;

end architecture behavioral;
