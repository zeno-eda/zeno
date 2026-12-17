-- test_wait_time_and_array_assign.vhd
-- Verifies:
-- 1. Generated array element assignments (ScheduleArrayAssign) are preserved as live
--    under dead-signal elimination with --trace-none.
-- 2. Process sensitivity lists are correctly un-subscribed during timed waits so
--    processes do not wake prematurely on intermediate clock toggles.

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_sub_elem is
    generic ( VAL : integer := 42 );
    port (
        clk   : in  std_logic;
        out_v : out std_logic_vector(7 downto 0)
    );
end entity;

architecture rtl of test_sub_elem is
begin
    process(clk)
    begin
        if rising_edge(clk) then
            out_v <= std_logic_vector(to_unsigned(VAL, 8));
        end if;
    end process;
end architecture;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_wait_time_and_array_assign is
end entity;

architecture sim of test_wait_time_and_array_assign is

    type byte_array_t is array (0 to 1) of std_logic_vector(7 downto 0);
    signal arr  : byte_array_t := (others => (others => '0'));
    signal clk  : std_logic := '0';
    signal done : boolean := false;

begin

    -- Free-running clock (period = 10 ns, half-period = 5 ns)
    clk_gen: process
    begin
        while not done loop
            clk <= not clk;
            wait for 5 ns;
        end loop;
        wait;
    end process;

    -- Subcomponent instances connected to array elements
    g_inst: for I in 0 to 1 generate
        sub_i: entity work.test_sub_elem
            generic map ( VAL => (I + 1) * 42 )
            port map (
                clk   => clk,
                out_v => arr(I)
            );
    end generate;

    -- Main test process
    main: process
        variable t_start : time;
        variable t_elapsed : time;
    begin
        -- 1. Test Array Element Assignment & Dead Signal Elimination
        wait until rising_edge(clk);
        wait until rising_edge(clk);
        assert arr(0) = std_logic_vector(to_unsigned(42, 8))
            report "FAILED: arr(0) port assignment eliminated or corrupted" severity error;
        assert arr(1) = std_logic_vector(to_unsigned(84, 8))
            report "FAILED: arr(1) port assignment eliminated or corrupted" severity error;

        -- 2. Test Sensitivity List Unsubscription on Timed Wait
        -- After waiting on clk, a subsequent 'wait for 20 ns' must not wake up
        -- on intermediate clock edges (5 ns, 10 ns, 15 ns).
        wait until rising_edge(clk);
        t_start := now;
        wait for 20 ns;
        t_elapsed := now - t_start;
        assert t_elapsed = 20 ns
            report "FAILED: Process woke prematurely on clock edge during timed wait" severity error;

        report "PASSED: test_wait_time_and_array_assign";
        done <= true;
        wait;
    end process;

end architecture;
