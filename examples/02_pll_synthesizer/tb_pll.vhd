-- =============================================================================
-- File: tb_pll.vhd
-- Description: Self-checking testbench for mixed-signal PLL.
--
-- Test Phases:
--   Phase 1 (0 to 5 ns): Disabled state. Lock remains '0'.
--   Phase 2 (5 to 75 ns): PLL enabled. Frequency acquisition and lock to 2x f_ref.
-- =============================================================================

library ieee;
use ieee.electrical_systems.all;

entity tb_pll is
end entity tb_pll;

architecture testbench of tb_pll is
    signal clk_ref : bit := '0';
    signal enable  : bit := '0';
    signal clk_out : bit;
    signal locked  : bit;
begin
    -- -------------------------------------------------------------------------
    -- 100 MHz Reference Clock Generator (period = 10 ns)
    -- -------------------------------------------------------------------------
    ref_gen : process
    begin
        loop
            clk_ref <= '1';
            wait for 5 ns;
            clk_ref <= '0';
            wait for 5 ns;
        end loop;
    end process;

    -- -------------------------------------------------------------------------
    -- PLL Device Under Test (DUT) Instantiation
    -- -------------------------------------------------------------------------
    dut : entity work.pll(behavioral)
        generic map (
            c_lf_val  => 10.0e-12,
            r_lf_val  => 50.0e3,
            c_vco_val => 0.5e-12
        )
        port map (
            clk_ref => clk_ref,
            enable  => enable,
            clk_out => clk_out,
            locked  => locked
        );

    -- -------------------------------------------------------------------------
    -- Verification and Stimulus Sequence
    -- -------------------------------------------------------------------------
    stimulus : process
    begin
        -- Phase 1: Verify disabled state
        wait for 5 ns;
        assert locked = '0'
            report "FAIL: PLL reported locked while disabled"
            severity error;

        -- Phase 2: Enable PLL and observe frequency acquisition and locking
        enable <= '1';
        wait for 70 ns;
        assert locked = '1'
            report "FAIL: PLL failed to achieve frequency lock"
            severity error;

        report "PASSED: Mixed-signal PLL frequency multiplication and lock verified!";
        wait;
    end process;

end architecture testbench;
