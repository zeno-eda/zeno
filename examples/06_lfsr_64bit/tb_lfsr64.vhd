library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_lfsr64 is
end entity tb_lfsr64;

architecture sim of tb_lfsr64 is
    constant CLK_PERIOD : time := 10 ns;
    constant SEED_VAL   : std_logic_vector(63 downto 0) := x"0123456789ABCDEF";
    constant ZERO_VEC   : std_logic_vector(63 downto 0) := (others => '0');

    signal clk  : std_logic := '0';
    signal rst  : std_logic := '1';
    signal en   : std_logic := '0';
    signal done : boolean   := false;
    signal q    : std_logic_vector(63 downto 0);
begin
    clk <= not clk after CLK_PERIOD / 2 when not done else '0';

    dut: entity work.lfsr64
        generic map (
            SEED => SEED_VAL
        )
        port map (
            clk => clk,
            rst => rst,
            en  => en,
            q   => q
        );

    process
        variable held_val : std_logic_vector(63 downto 0);
        variable prev_val : std_logic_vector(63 downto 0);
    begin
        -- 1. Verify synchronous reset holds initial seed
        wait for 2 * CLK_PERIOD;
        assert q = SEED_VAL
            report "FAIL: LFSR did not load SEED during reset"
            severity failure;

        -- 2. Release reset with en = '0' and verify hold behavior
        rst <= '0';
        held_val := q;
        wait for 5 * CLK_PERIOD;
        assert q = held_val
            report "FAIL: LFSR changed state while disabled"
            severity failure;

        -- 3. Enable LFSR for 1,000 clock cycles and verify pseudo-random progression
        en <= '1';
        prev_val := q;
        for cycle in 1 to 1000 loop
            wait until rising_edge(clk);
            wait for 1 ns;
            assert q /= ZERO_VEC
                report "FAIL: LFSR entered all-zero lockup state"
                severity failure;
            assert q /= prev_val
                report "FAIL: LFSR output stalled while enabled"
                severity failure;
            assert q /= SEED_VAL
                report "FAIL: LFSR returned to initial seed prematurely"
                severity failure;
            prev_val := q;
        end loop;

        done <= true;
        report "PASSED: 64-bit LFSR verified over 1000 cycles (final q=0x"
            & to_hstring(q) & ")"
            severity note;
        wait;
    end process;
end architecture sim;
