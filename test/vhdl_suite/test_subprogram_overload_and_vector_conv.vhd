library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_subprogram_overload_and_vector_conv is
end entity;

architecture sim of test_subprogram_overload_and_vector_conv is
    -- Function returning scalar integer
    function clog2_f(x : natural) return natural is
    begin
        for i in 0 to 31 loop
            if (2**i >= x) then
                return i;
            end if;
        end loop;
        return 0;
    end function;

    constant NUM_BITS : natural := 8;

    -- Signal declared using clog2_f in discrete range bound
    signal sample_cnt : std_ulogic_vector(clog2_f(NUM_BITS) downto 0) := (others => '0');

begin
    process
        variable slv_val : std_ulogic_vector(7 downto 0) := "10101010";
        variable bv_val  : bit_vector(7 downto 0);
        variable cnt_val : natural;
    begin
        -- Test 1: Subprogram overload resolution with expected type fallback (clog2_f in assertion & math context)
        cnt_val := clog2_f(NUM_BITS);
        assert cnt_val = 3 report "FAILED: clog2_f returned " & integer'image(cnt_val) severity error;
        assert 2**clog2_f(NUM_BITS) = NUM_BITS report "FAILED: exponentiation with clog2_f return" severity error;

        -- Test 2: Predefined vector conversion functions (to_bitvector)
        bv_val := to_bitvector(slv_val);
        assert bv_val(7) = '1' and bv_val(6) = '0' report "FAILED: to_bitvector conversion" severity error;

        -- Test 3: Array aggregate assignment to target with subprogram-bounded range
        sample_cnt <= (others => '1');
        wait for 1 fs;
        assert sample_cnt = "1111" report "FAILED: sample_cnt assignment" severity error;

        report "PASSED: Subprogram Overload and Vector Conversion Tests";
        wait;
    end process;
end architecture;
