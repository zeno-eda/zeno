library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

-- Stress test for subprogram overloading.
-- Exercises scenarios that would FAIL without the overload-resolution
-- architecture changes:
--
-- 1. Expected-return-type propagation through nested calls (Tests 1–3)
--    — would break without non-fatal cost computation + best-match selection
-- 2. Overloaded function in array range bound (Test 4)
--    — would break without expected-type clearing in range expressions
-- 3. to_bitvector conversion (Test 5)
--    — would break without the added std_logic_1164 function
entity test_overloading_stress is
end entity;

architecture sim of test_overloading_stress is

    type color_t is (red, green, blue, alpha);
    type shape_t is (circle, square, triangle);

    -- Three overloads of "convert":
    function convert(x : integer) return color_t is
    begin
        case x is
            when 0 => return red;
            when 1 => return green;
            when 2 => return blue;
            when others => return alpha;
        end case;
    end function;

    function convert(x : real) return shape_t is
    begin
        if x > 0.5 then
            return circle;
        else
            return square;
        end if;
    end function;

    function convert(x : real) return color_t is
    begin
        if x > 0.9 then
            return blue;
        elsif x > 0.4 then
            return green;
        else
            return red;
        end if;
    end function;

    -- Two overloads of "process_val" with DIFFERENT return types.
    -- The expected return type disambiguates which overload to use,
    -- which in turn determines what return type "convert" must have.
    function process_val(c : color_t) return integer is
    begin
        case c is
            when red => return 100;
            when green => return 200;
            when blue => return 300;
            when alpha => return 400;
        end case;
    end function;

    function process_val(s : shape_t) return boolean is
    begin
        case s is
            when circle => return true;
            when square => return false;
            when triangle => return true;
        end case;
    end function;

    -- clog2_bits overloaded (natural and real params) for range-bound test
    function clog2_bits(x : natural) return natural is
    begin
        if x <= 1 then return 0;
        elsif x <= 2 then return 1;
        elsif x <= 4 then return 2;
        elsif x <= 8 then return 3;
        else return 6;
        end if;
    end function;

    function clog2_bits(x : real) return natural is
    begin
        if x <= 1.0 then return 0;
        elsif x <= 2.0 then return 1;
        elsif x <= 4.0 then return 2;
        elsif x <= 8.0 then return 3;
        else return 6;
        end if;
    end function;

    constant NUM_BITS : natural := 4;
    -- clog2_bits(NUM_BITS) must resolve to the natural overload
    -- even though the outer expected type is std_ulogic_vector.
    signal slv_data : std_ulogic_vector(clog2_bits(NUM_BITS) downto 0) := (others => '0');

begin
    process
        variable v_int  : integer;
        variable v_bool  : boolean;
        variable bv       : bit_vector(7 downto 0);
        variable slv_val  : std_ulogic_vector(7 downto 0) := "10101010";
    begin
        ------------------------------------------------------------------
        -- Test 1: Expected return type (integer) disambiguates nested
        -- overload resolution.
        --   process_val(color_t) return integer  — viable (returns integer)
        --   process_val(shape_t) return boolean   — NOT viable (returns bool)
        -- So convert(0.3) must return color_t → overload 3 (real→color_t).
        -- 0.3 is in (0, 0.4] → returns red → process_val(red) = 100.
        ------------------------------------------------------------------
        v_int := process_val(convert(0.3));
        assert v_int = 100
            report "FAILED Test 1: expected 100 (red), got "
                   & integer'image(v_int)
            severity error;

        ------------------------------------------------------------------
        -- Test 2: Expected return type (boolean) disambiguates.
        --   process_val(shape_t) return boolean — viable
        --   process_val(color_t) return integer — NOT viable (returns int)
        -- So convert(0.6) must return shape_t → overload 2 (real→shape_t).
        -- 0.6 > 0.5 → circle → process_val(circle) = true.
        ------------------------------------------------------------------
        v_bool := process_val(convert(0.6));
        assert v_bool
            report "FAILED Test 2: expected true (circle)"
            severity error;

        ------------------------------------------------------------------
        -- Test 3: Integer argument disambiguates convert directly.
        --   convert(integer) → color_t (only overload taking integer)
        --   process_val(color_t) → integer → matches assignment.
        -- convert(0) → red → process_val(red) = 100.
        ------------------------------------------------------------------
        v_int := process_val(convert(0));
        assert v_int = 100
            report "FAILED Test 3: expected 100 (red), got "
                   & integer'image(v_int)
            severity error;

        ------------------------------------------------------------------
        -- Test 4: Overloaded function call in array range bound.
        -- clog2_bits(NUM_BITS) — NUM_BITS is natural → natural overload.
        -- clog2_bits(4) = 2 → signal is 3 bits wide.
        -- Without the expected-type-clearing fix, std_ulogic_vector would
        -- leak into clog2_bits's return-type check and cause failure.
        ------------------------------------------------------------------
        slv_data <= (others => '1');
        wait for 1 fs;
        assert slv_data'length = 3
            report "FAILED Test 4: slv_data length should be 3, got "
                   & integer'image(slv_data'length)
            severity error;

        ------------------------------------------------------------------
        -- Test 5: to_bitvector conversion
        ------------------------------------------------------------------
        bv := to_bitvector(slv_val);
        assert bv(7) = '1' and bv(6) = '0'
            report "FAILED Test 5: to_bitvector conversion"
            severity error;

        report "PASSED: Overloaded Stress Test";
        wait;
    end process;
end architecture;
