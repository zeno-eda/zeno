-- test_array_assignment_comprehensive.vhd
-- Comprehensive test for VHDL array assignments:
-- 1. Aggregates (positional, named, slice-level, target aggregates)
-- 2. Generic arrays and slices (slice bounds defined via entity generics)
-- 3. Dynamic indices (reads/writes using loop variables and dynamic expressions)
-- 4. Non-standard array types (integer and real vectors with to/downto ranges)

library ieee;
use ieee.std_logic_1164.all;

entity generic_slicer is
    generic (
        G_LEFT  : integer;
        G_RIGHT : integer;
        G_DOWN  : boolean
    );
    port (
        input_arr  : in  std_logic_vector(7 downto 0);
        output_arr : out std_logic_vector(7 downto 0)
    );
end entity;

architecture beh of generic_slicer is
begin
    process(input_arr)
        variable temp : std_logic_vector(7 downto 0) := "00000000";
    begin
        if G_DOWN then
            temp(G_LEFT downto G_RIGHT) := input_arr(G_LEFT downto G_RIGHT);
        else
            temp(G_RIGHT to G_LEFT) := input_arr(G_RIGHT to G_LEFT);
        end if;
        output_arr <= temp;
    end process;
end architecture;

library ieee;
use ieee.std_logic_1164.all;

entity generic_array_entity is
    generic (
        G_SIZE : integer
    );
    port (
        p_in  : in  std_logic_vector(G_SIZE - 1 downto 0);
        p_out : out std_logic_vector(G_SIZE - 1 downto 0)
    );
end entity;

architecture beh of generic_array_entity is
begin
    process(p_in)
        variable temp : std_logic_vector(G_SIZE - 1 downto 0);
    begin
        temp := (others => '0');
        temp(G_SIZE - 2 downto 1) := p_in(G_SIZE - 2 downto 1);
        p_out <= temp;
    end process;
end architecture;

-- Main test entity
library ieee;
use ieee.std_logic_1164.all;

entity test_array_assignment_comprehensive is
end entity;

architecture tb of test_array_assignment_comprehensive is
    -- Custom array types
    type real_vector is array (integer range <>) of real;
    type custom_int_vector is array (integer range <>) of integer;

    signal sig_in  : std_logic_vector(7 downto 0) := "11111111";
    signal sig_out : std_logic_vector(7 downto 0);
    
    -- Signals for testing generic array entity
    signal sig_gen_in  : std_logic_vector(7 downto 0) := "11111111";
    signal sig_gen_out : std_logic_vector(7 downto 0);

    -- Signals for testing direct signal slice assignments and dynamic indices
    signal sig_slice_dest : std_logic_vector(7 downto 0) := "00000000";
    signal sig_dyn_arr    : std_logic_vector(7 downto 0) := "00000000";
    
begin

    -- Instantiate the generic slicer
    U_slicer_downto: entity work.generic_slicer
        generic map (
            G_LEFT  => 5,
            G_RIGHT => 2,
            G_DOWN  => true
        )
        port map (
            input_arr  => sig_in,
            output_arr => sig_out
        );

    -- Instantiate the generic array entity
    U_gen_arr: entity work.generic_array_entity
        generic map (
            G_SIZE => 8
        )
        port map (
            p_in  => sig_gen_in,
            p_out => sig_gen_out
        );

    test_runner: process
        -- Variables for testing aggregates
        variable v_std_8 : std_logic_vector(7 downto 0);
        variable v_bit_8 : bit_vector(7 downto 0);
        
        -- Variables for testing non-standard array slices (downto and to)
        variable v_int_downto  : custom_int_vector(10 downto 1) := (10, 9, 8, 7, 6, 5, 4, 3, 2, 1);
        variable v_int_downto2 : custom_int_vector(20 downto 11) := (20, 19, 18, 17, 16, 15, 14, 13, 12, 11);
        variable v_int_to      : custom_int_vector(1 to 10)     := (1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
        
        variable v_real_downto : real_vector(5 downto 0) := (5.0, 4.0, 3.0, 2.0, 1.0, 0.0);
        variable v_real_to     : real_vector(0 to 5)     := (0.0, 1.0, 2.0, 3.0, 4.0, 5.0);

        -- Target aggregate variables
        variable v_single_bit1 : std_logic;
        variable v_std_2       : std_logic_vector(1 downto 0);

        -- Variables for dynamic indices
        variable v_dyn_arr : custom_int_vector(0 to 7) := (0, 0, 0, 0, 0, 0, 0, 0);
        variable v_dyn_idx : integer;
        variable v_sum     : integer;
        -- Procedure to test slice assignments on unconstrained parameters
        procedure modify_slice(arr : inout custom_int_vector) is
        begin
            arr(arr'left downto arr'left - 2) := (100, 200, 300);
        end procedure;
    begin
        ---------------------------------------------------------
        -- 1. Test Aggregates (Positional, Named, others)
        ---------------------------------------------------------
        -- Positional aggregate assignment
        v_std_8 := ('1', '0', '1', '0', '1', '0', '1', '0');
        assert v_std_8 = "10101010" report "FAILED: Positional aggregate assignment to std_logic_vector" severity failure;
        
        -- Named aggregate assignment
        v_std_8 := (7 => '1', 0 => '1', others => '0');
        assert v_std_8 = "10000001" report "FAILED: Named aggregate assignment to std_logic_vector" severity failure;
        
        -- Aggregate assigned to a slice (downto)
        v_std_8 := "00000000";
        v_std_8(5 downto 2) := ('1', '1', '0', '0');
        assert v_std_8 = "00110000" report "FAILED: Aggregate assignment to downto slice" severity failure;

        -- Aggregate assigned to a slice (to)
        v_bit_8 := "00000000";
        v_bit_8(2 to 5) := ('1', '1', '0', '0');
        assert v_bit_8 = "00001100" report "FAILED: Aggregate assignment to to slice" severity failure;

        -- Target aggregate assignment (tuple-like assignment on LHS)
        (v_std_2, v_single_bit1) := std_logic_vector'("101");
        assert v_std_2 = "10" report "FAILED: Target aggregate assignment v_std_2" severity failure;
        assert v_single_bit1 = '1' report "FAILED: Target aggregate assignment v_single_bit1" severity failure;

        -- Test slice assignment using another vector's range attribute
        v_std_8 := "10101010";
        v_std_2 := v_std_8(v_std_2'range);
        assert v_std_2 = "10" report "FAILED: slice assignment using 'range attribute" severity failure;

        ---------------------------------------------------------
        -- 2. Test Non-Standard Array Slices (downto and to)
        ---------------------------------------------------------
        -- Downto custom array slice assignment
        v_int_downto(8 downto 6) := (100, 200, 300);
        assert v_int_downto(10) = 10 report "FAILED: v_int_downto(10)" severity failure;
        assert v_int_downto(9)  = 9  report "FAILED: v_int_downto(9)"  severity failure;
        assert v_int_downto(8)  = 100 report "FAILED: v_int_downto(8)" severity failure;
        assert v_int_downto(7)  = 200 report "FAILED: v_int_downto(7)" severity failure;
        assert v_int_downto(6)  = 300 report "FAILED: v_int_downto(6)" severity failure;
        assert v_int_downto(5)  = 5  report "FAILED: v_int_downto(5)"  severity failure;
        assert v_int_downto(1)  = 1  report "FAILED: v_int_downto(1)"  severity failure;

        -- Test slice assignment in procedure with unconstrained parameter
        v_int_downto := (10, 9, 8, 7, 6, 5, 4, 3, 2, 1);
        modify_slice(v_int_downto);
        assert v_int_downto(10) = 100 report "FAILED: proc v_int_downto(10)" severity failure;
        assert v_int_downto(9)  = 200 report "FAILED: proc v_int_downto(9)"  severity failure;
        assert v_int_downto(8)  = 300 report "FAILED: proc v_int_downto(8)" severity failure;
        assert v_int_downto(7)  = 7   report "FAILED: proc v_int_downto(7)" severity failure;
        assert v_int_downto(6)  = 6   report "FAILED: proc v_int_downto(6)" severity failure;
        assert v_int_downto(5)  = 5   report "FAILED: proc v_int_downto(5)"  severity failure;
        assert v_int_downto(1)  = 1   report "FAILED: proc v_int_downto(1)"  severity failure;

        -- Test slice assignment in procedure called with different bounds
        v_int_downto2 := (20, 19, 18, 17, 16, 15, 14, 13, 12, 11);
        modify_slice(v_int_downto2);
        assert v_int_downto2(20) = 100 report "FAILED: proc v_int_downto2(20)" severity failure;
        assert v_int_downto2(19) = 200 report "FAILED: proc v_int_downto2(19)" severity failure;
        assert v_int_downto2(18) = 300 report "FAILED: proc v_int_downto2(18)" severity failure;
        assert v_int_downto2(17) = 17  report "FAILED: proc v_int_downto2(17)" severity failure;
        assert v_int_downto2(16) = 16  report "FAILED: proc v_int_downto2(16)" severity failure;
        assert v_int_downto2(15) = 15  report "FAILED: proc v_int_downto2(15)" severity failure;
        assert v_int_downto2(11) = 11  report "FAILED: proc v_int_downto2(11)" severity failure;

        -- To custom array slice assignment
        v_int_to(3 to 5) := (30, 40, 50);
        assert v_int_to(1) = 1 report "FAILED: v_int_to(1)" severity failure;
        assert v_int_to(2) = 2 report "FAILED: v_int_to(2)" severity failure;
        assert v_int_to(3) = 30 report "FAILED: v_int_to(3)" severity failure;
        assert v_int_to(4) = 40 report "FAILED: v_int_to(4)" severity failure;
        assert v_int_to(5) = 50 report "FAILED: v_int_to(5)" severity failure;
        assert v_int_to(6) = 6 report "FAILED: v_int_to(6)" severity failure;

        -- Real vector slices (downto and to)
        v_real_downto(4 downto 2) := (40.0, 30.0, 20.0);
        assert v_real_downto(5) = 5.0 report "FAILED: v_real_downto(5)" severity failure;
        assert v_real_downto(4) = 40.0 report "FAILED: v_real_downto(4)" severity failure;
        assert v_real_downto(3) = 30.0 report "FAILED: v_real_downto(3)" severity failure;
        assert v_real_downto(2) = 20.0 report "FAILED: v_real_downto(2)" severity failure;
        assert v_real_downto(1) = 1.0 report "FAILED: v_real_downto(1)" severity failure;

        v_real_to(2 to 4) := (20.0, 30.0, 40.0);
        assert v_real_to(1) = 1.0 report "FAILED: v_real_to(1)" severity failure;
        assert v_real_to(2) = 20.0 report "FAILED: v_real_to(2)" severity failure;
        assert v_real_to(3) = 30.0 report "FAILED: v_real_to(3)" severity failure;
        assert v_real_to(4) = 40.0 report "FAILED: v_real_to(4)" severity failure;
        assert v_real_to(5) = 5.0 report "FAILED: v_real_to(5)" severity failure;

        ---------------------------------------------------------
        -- 3. Test Dynamic Indices
        ---------------------------------------------------------
        -- Write using a dynamic index inside a loop
        for i in 0 to 7 loop
            v_dyn_arr(i) := i * 10;
        end loop;
        
        -- Verify using dynamic index read
        v_sum := 0;
        for i in 0 to 7 loop
            v_sum := v_sum + v_dyn_arr(i);
        end loop;
        assert v_sum = 280 report "FAILED: dynamic index read/write loop" severity failure;

        v_dyn_idx := 4;
        v_dyn_arr(v_dyn_idx) := 999;
        assert v_dyn_arr(4) = 999 report "FAILED: dynamic index write" severity failure;
        assert v_dyn_arr(v_dyn_idx) = 999 report "FAILED: dynamic index read" severity failure;

        ---------------------------------------------------------
        -- 4. Test Generic Slice / Array Signal instantiation
        ---------------------------------------------------------
        -- Change input signals and wait for them to update
        sig_in <= "10101010";
        sig_gen_in <= "11000011";
        wait for 1 ps;
        
        -- Direct signal slice assignment
        sig_slice_dest(5 downto 2) <= sig_in(5 downto 2);

        -- Signal dynamic index assignment
        for i in 0 to 7 loop
            sig_dyn_arr(i) <= sig_in(i);
        end loop;

        wait for 1 ps;
        
        -- U_slicer_downto has G_LEFT = 5, G_RIGHT = 2.
        -- Slices input_arr(5 downto 2) to output_arr(5 downto 2).
        -- input_arr = "10101010" (indices: 7=>1, 6=>0, 5=>1, 4=>0, 3=>1, 2=>0, 1=>1, 0=>0)
        -- input_arr(5 downto 2) = "1010"
        -- output_arr(5 downto 2) should be "1010". Other bits of output_arr should be '0'.
        -- So output_arr should be "00101000".
        assert sig_out = "00101000" report "FAILED: generic slice assignment on signal" severity failure;

        -- U_gen_arr has G_SIZE = 8.
        -- p_in = "11000011". Slices p_in(6 downto 1) to p_out(6 downto 1).
        -- p_in(6 downto 1) = "100001"
        -- p_out should be "01000010" (since other bits are '0').
        assert sig_gen_out = "01000010" report "FAILED: generic array entity slice assignment" severity failure;

        -- Direct signal slice assignment check
        -- sig_in = "10101010". sig_in(5 downto 2) = "1010"
        -- sig_slice_dest(5 downto 2) <= "1010"
        -- sig_slice_dest should be "00101000"
        assert sig_slice_dest = "00101000" report "FAILED: direct signal slice assignment" severity failure;

        -- Signal dynamic index assignment check
        assert sig_dyn_arr = sig_in report "FAILED: signal dynamic index assignment" severity failure;

        report "PASSED";
        wait;
    end process;
end architecture;
