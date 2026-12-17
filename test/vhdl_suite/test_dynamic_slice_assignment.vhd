library ieee;
use ieee.std_logic_1164.all;

entity test_dynamic_slice_assignment is
end entity;

architecture sim of test_dynamic_slice_assignment is
    signal sig_dest_downto : std_logic_vector(3 downto 0) := "0000";
    signal sig_dest_to     : std_logic_vector(0 to 3) := "0000";
begin
    process
        variable var_dest_downto : std_logic_vector(3 downto 0) := "0000";
        variable var_dest_to     : std_logic_vector(0 to 3) := "0000";
        variable var_src          : std_logic_vector(1 downto 0) := "11";

        -- Dynamic boundaries
        variable i2 : integer := 2;
        variable i1 : integer := 1;
        variable i0 : integer := 0;
        variable i3 : integer := 3;

    begin
        -- ==========================================
        -- Test 1: Variable downto array, downto slice
        -- ==========================================
        var_dest_downto := "0000";
        var_dest_downto(i2 downto i1) := var_src; -- dest(2 downto 1) := "11"
        assert var_dest_downto = "0110" report "FAILED: var_dest_downto(2 downto 1) got " & to_string(var_dest_downto) severity error;

        -- ==========================================
        -- Test 2: Variable downto array, to slice (ascending)
        -- ==========================================
        var_dest_downto := "0000";
        var_src := "10";
        var_dest_downto(i1 to i2) := var_src; -- dest(1) := '1', dest(2) := '0' -> "0010" (since index 2 is MSB, 1 is LSB)
        assert var_dest_downto = "0010" report "FAILED: var_dest_downto(1 to 2) got " & to_string(var_dest_downto) severity error;

        -- ==========================================
        -- Test 3: Variable to array, downto slice
        -- ==========================================
        var_dest_to := "0000";
        var_src := "10";
        var_dest_to(i2 downto i1) := var_src; -- dest(2) := '1', dest(1) := '0' -> "0010" (since index 0 is MSB, 3 is LSB)
        -- Wait, var_dest_to is "0 to 3".
        -- dest(2 downto 1) := "10" means index 2 (left-most in slice) gets '1', index 1 gets '0'.
        -- So index 2 is '1', index 1 is '0'.
        -- Therefore, var_dest_to should be "0010".
        assert var_dest_to = "0010" report "FAILED: var_dest_to(2 downto 1) got " & to_string(var_dest_to) severity error;

        -- ==========================================
        -- Test 4: Variable to array, to slice
        -- ==========================================
        var_dest_to := "0000";
        var_src := "11";
        var_dest_to(i1 to i2) := var_src;
        assert var_dest_to = "0110" report "FAILED: var_dest_to(1 to 2) got " & to_string(var_dest_to) severity error;

        -- ==========================================
        -- Test 5: Dynamic slice to dynamic slice assignment
        -- ==========================================
        var_dest_downto := "0000";
        var_dest_to := "1100";
        -- Assign from to-array slice to downto-array slice
        var_dest_downto(i2 downto i1) := var_dest_to(i0 to i1); -- dest_downto(2 downto 1) := dest_to(0 to 1) -> "11"
        assert var_dest_downto = "0110" report "FAILED: slice to slice got " & to_string(var_dest_downto) severity error;

        -- ==========================================
        -- Test 6: Null slice assignments (should do nothing)
        -- ==========================================
        var_dest_downto := "1111";
        -- i1 downto i2 is null slice since 1 < 2
        var_dest_downto(i1 downto i2) := "00";
        assert var_dest_downto = "1111" report "FAILED: null slice assignment modified variable" severity error;

        -- ==========================================
        -- Test 7: Signal dynamic slice assignment
        -- ==========================================
        sig_dest_downto <= "0000";
        sig_dest_to <= "0000";
        wait for 1 fs;

        sig_dest_downto(i2 downto i1) <= "11";
        sig_dest_to(i1 to i2) <= "11";
        wait for 1 fs;

        assert sig_dest_downto = "0110" report "FAILED: sig_dest_downto(2 downto 1) got " & to_string(sig_dest_downto) severity error;
        assert sig_dest_to = "0110" report "FAILED: sig_dest_to(1 to 2) got " & to_string(sig_dest_to) severity error;

        report "PASSED: Dynamic Slice Assignment Test";
        wait;
    end process;
end architecture;
