-- test_vector_element_signal_assignment.vhd
-- Verifies individual vector element and subelement assignments across concurrent
-- and sequential processes, records, and generate loops.
-- Specifically guards against regressions where assigning individual vector bits/slices
-- incorrectly calculates vector lengths (e.g. defaulting to length 1 due to annotated AST bounds)
-- or where concurrent assignments to individual vector elements inside composite structures
-- clobber unassigned elements during delta cycle merges.

library ieee;
use ieee.std_logic_1164.all;

entity test_vector_element_signal_assignment is
end entity test_vector_element_signal_assignment;

architecture sim of test_vector_element_signal_assignment is
    -- Record containing vectors and array of vectors (similar to CPU prefetch / FIFO interfaces)
    type arr_vec_t is array (0 to 1) of std_ulogic_vector(7 downto 0);
    type ctrl_rec_t is record
        we    : std_ulogic_vector(1 downto 0);
        wdata : arr_vec_t;
    end record ctrl_rec_t;

    signal clk   : std_ulogic := '0';
    signal en0   : std_ulogic := '0';
    signal en1   : std_ulogic := '0';

    -- Standalone vector signals
    signal vec2  : std_ulogic_vector(1 downto 0) := "00";
    signal vec4  : std_logic_vector(3 downto 0) := "0000";

    -- Composite record signal
    signal r     : ctrl_rec_t;

    -- Subelement signals driven from generate instances
    signal gen_avail : std_ulogic_vector(1 downto 0) := "00";
begin
    -- 10 ns clock
    clk <= not clk after 5 ns;

    -- Test 1: Concurrent assignments to individual bits of standalone vectors
    vec2(0) <= en0;
    vec2(1) <= en1;

    vec4(0) <= en0;
    vec4(2) <= en1;

    -- Test 2: Concurrent assignments to individual bits of vector inside record
    r.we(0) <= en0;
    r.we(1) <= en1;

    -- Test 3: Concurrent assignments to array-of-vector elements inside record
    r.wdata(0) <= x"A5" when en0 = '1' else x"00";
    r.wdata(1) <= x"5A" when en1 = '1' else x"00";

    -- Test 4: Subelement assignments to vector inside generate loop
    gen_loop: for i in 0 to 1 generate
        gen_proc: process(clk)
        begin
            if rising_edge(clk) then
                if r.we(i) = '1' then
                    gen_avail(i) <= '1';
                else
                    gen_avail(i) <= '0';
                end if;
            end if;
        end process gen_proc;
    end generate gen_loop;

    -- Main stimulus and verification process
    stim: process
    begin
        -- Step 0: Initial state verification
        wait for 12 ns;
        assert r.we = "00" report "FAILED: Init r.we" severity failure;
        assert r.wdata(0) = x"00" and r.wdata(1) = x"00" report "FAILED: Init r.wdata" severity failure;
        assert gen_avail = "00" report "FAILED: Init gen_avail" severity failure;

        -- Step 1: Assert only bit 0
        en0 <= '1';
        en1 <= '0';
        wait for 2 ns; -- settle delta cycles
        assert vec2(0) = '1' and vec2(1) = '0' report "FAILED: Step 1 vec2(0)=1 vec2(1)=0" severity failure;
        assert vec4(0) = '1' and vec4(2) = '0' report "FAILED: Step 1 vec4" severity failure;
        assert r.we(0) = '1' and r.we(1) = '0' report "FAILED: Step 1 r.we(0)=1 r.we(1)=0" severity failure;
        assert r.wdata(0) = x"A5" and r.wdata(1) = x"00" report "FAILED: Step 1 r.wdata" severity failure;

        wait until rising_edge(clk);
        wait for 1 ns;
        assert gen_avail(0) = '1' and gen_avail(1) = '0' report "FAILED: Step 1 gen_avail(0)=1 gen_avail(1)=0" severity failure;

        -- Step 2: Assert only bit 1
        en0 <= '0';
        en1 <= '1';
        wait for 2 ns;
        assert vec2(0) = '0' and vec2(1) = '1' report "FAILED: Step 2 vec2(0)=0 vec2(1)=1" severity failure;
        assert vec4(0) = '0' and vec4(2) = '1' report "FAILED: Step 2 vec4" severity failure;
        assert r.we(0) = '0' and r.we(1) = '1' report "FAILED: Step 2 r.we(0)=0 r.we(1)=1" severity failure;
        assert r.wdata(0) = x"00" and r.wdata(1) = x"5A" report "FAILED: Step 2 r.wdata" severity failure;

        wait until rising_edge(clk);
        wait for 1 ns;
        assert gen_avail(0) = '0' and gen_avail(1) = '1' report "FAILED: Step 2 gen_avail(0)=0 gen_avail(1)=1" severity failure;

        -- Step 3: Assert both bit 0 and bit 1 simultaneously
        en0 <= '1';
        en1 <= '1';
        wait for 2 ns;
        assert vec2(0) = '1' and vec2(1) = '1' report "FAILED: Step 3 vec2(0)=1 vec2(1)=1" severity failure;
        assert vec4(0) = '1' and vec4(2) = '1' report "FAILED: Step 3 vec4" severity failure;
        assert r.we(0) = '1' and r.we(1) = '1' report "FAILED: Step 3 r.we(0)=1 r.we(1)=1" severity failure;
        assert r.wdata(0) = x"A5" and r.wdata(1) = x"5A" report "FAILED: Step 3 r.wdata" severity failure;

        wait until rising_edge(clk);
        wait for 1 ns;
        assert gen_avail(0) = '1' and gen_avail(1) = '1' report "FAILED: Step 3 gen_avail(0)=1 gen_avail(1)=1" severity failure;

        -- Step 4: Deassert both
        en0 <= '0';
        en1 <= '0';
        wait for 2 ns;
        assert vec2 = "00" report "FAILED: Step 4 vec2" severity failure;
        assert r.we = "00" report "FAILED: Step 4 r.we" severity failure;
        assert r.wdata(0) = x"00" and r.wdata(1) = x"00" report "FAILED: Step 4 r.wdata" severity failure;

        wait until rising_edge(clk);
        wait for 1 ns;
        assert gen_avail = "00" report "FAILED: Step 4 gen_avail" severity failure;

        report "PASSED: test_vector_element_signal_assignment";
        wait;
    end process stim;

end architecture sim;
