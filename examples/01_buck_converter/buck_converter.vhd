-- =============================================================================
-- File: buck_converter.vhd
-- Description: Synchronous Step-Down (Buck) DC-DC Converter in VHDL-AMS.
--
-- This model demonstrates:
--   1. Conservative electrical terminals and Kirchhoff's Current Law (KCL).
--   2. Continuous-time reactive differential equations (L*di/dt, C*dv/dt).
--   3. Switching devices with finite ON and OFF resistances.
--   4. Mixed-signal threshold detection using the 'above attribute.
--   5. A digital bang-bang / PWM switching controller process.
-- =============================================================================

library ieee;
use ieee.electrical_systems.all;

entity buck_converter is
    generic (
        v_target : real := 2.5;       -- Regulated target output voltage (V)
        l_ind    : real := 100.0e-9;  -- Filter inductance (100 nH)
        c_cap    : real := 2.0e-9;    -- Filter capacitance (2 nF)
        r_on     : real := 0.05;      -- Switch ON resistance (50 mOhm)
        r_off    : real := 100.0e3    -- Switch OFF resistance (100 kOhm)
    );
    port (
        terminal vin  : electrical;   -- Input supply terminal
        terminal vout : electrical;   -- Regulated output terminal
        signal enable : in  bit;      -- Module enable input ('1' = active)
        signal pgood  : out bit       -- Power Good output ('1' = regulated)
    );
end entity buck_converter;

architecture behavioral of buck_converter is
    -- Internal switching node between the high-side and low-side switches
    terminal sw_node : electrical;

    -- Digital gate drive control signals
    signal gate_hi : bit := '0';
    signal gate_lo : bit := '0';

    -- Branch quantities across and through circuit components
    quantity v_sw_hi across i_sw_hi through vin to sw_node;
    quantity v_sw_lo across i_sw_lo through sw_node to ground;
    quantity v_inductor across i_inductor through sw_node to vout;
    quantity v_capacitor across i_capacitor through vout to ground;

    -- Quantity for output voltage threshold sensing
    quantity v_out_sense across vout to ground;

    -- Boolean flag driven by analog threshold crossing
    signal vout_above_target : boolean := false;
begin
    -- -------------------------------------------------------------------------
    -- High-side synchronous MOSFET switch
    -- Connects vin to sw_node with r_on when closed, r_off when open.
    -- -------------------------------------------------------------------------
    if (enable = '1' and gate_hi = '1') use
        v_sw_hi == i_sw_hi * r_on;
    else use
        v_sw_hi == i_sw_hi * r_off;
    end use;

    -- -------------------------------------------------------------------------
    -- Low-side synchronous MOSFET switch (freewheeling path)
    -- Clamps sw_node to ground with r_on when closed, r_off when open.
    -- -------------------------------------------------------------------------
    if (enable = '1' and gate_lo = '1') use
        v_sw_lo == i_sw_lo * r_on;
    else use
        v_sw_lo == i_sw_lo * r_off;
    end use;

    -- -------------------------------------------------------------------------
    -- LC Output Filter Constitutive Equations:
    --   Inductor:  V_L = L * d(I_L)/dt
    --   Capacitor: I_C = C * d(V_C)/dt
    -- -------------------------------------------------------------------------
    v_inductor == l_ind * i_inductor'dot;
    i_capacitor == c_cap * v_capacitor'dot;

    -- -------------------------------------------------------------------------
    -- Mixed-Signal Voltage Comparator:
    -- Evaluates continuous v_out_sense against the real generic v_target.
    -- Creates an event whenever v_out_sense crosses v_target.
    -- -------------------------------------------------------------------------
    vout_above_target <= v_out_sense'above(v_target);

    -- -------------------------------------------------------------------------
    -- Power Good Monitor:
    -- Asserts once output voltage crosses the regulation target.
    -- -------------------------------------------------------------------------
    pgood_proc : process
    begin
        wait until vout_above_target;
        pgood <= '1';
        wait;
    end process;

    -- -------------------------------------------------------------------------
    -- Digital Switching Controller (50 MHz / 20 ns period):
    -- If output is below target: turn ON high-side, turn OFF low-side.
    -- If output is above target: turn OFF high-side, turn ON low-side.
    -- -------------------------------------------------------------------------
    control_proc : process
    begin
        loop
            if enable = '1' then
                if not vout_above_target then
                    gate_hi <= '1';
                    gate_lo <= '0';
                else
                    gate_hi <= '0';
                    gate_lo <= '1';
                end if;
            else
                gate_hi <= '0';
                gate_lo <= '0';
            end if;
            wait for 10 ns;
        end loop;
    end process;

end architecture behavioral;
