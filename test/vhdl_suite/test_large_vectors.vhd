library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std_unsigned.all;

entity test_large_vectors is
end entity;

architecture sim of test_large_vectors is
    constant SIZE : integer := 4096;

    -- Custom Ripple Carry Adder for arbitrary length std_logic_vector
    function rca_add(l, r : std_logic_vector) return std_logic_vector is
        variable sum : std_logic_vector(l'range);
        variable carry : std_logic := '0';
    begin
        for i in l'low to l'high loop
            sum(i) := l(i) xor r(i) xor carry;
            carry := (l(i) and r(i)) or (carry and (l(i) xor r(i)));
        end loop;
        return sum;
    end function;

    -- Custom Ripple Carry Subtractor
    function rca_sub(l, r : std_logic_vector) return std_logic_vector is
        variable diff : std_logic_vector(l'range);
        variable borrow : std_logic := '0';
    begin
        for i in l'low to l'high loop
            diff(i) := l(i) xor r(i) xor borrow;
            borrow := ((not l(i)) and r(i)) or (borrow and (not (l(i) xor r(i))));
        end loop;
        return diff;
    end function;

begin
    process
        variable a : std_logic_vector(SIZE-1 downto 0);
        variable b : std_logic_vector(SIZE-1 downto 0);
        variable c : std_logic_vector(SIZE-1 downto 0);
        variable d : std_logic_vector(SIZE-1 downto 0);
        
        variable sub_a : std_logic_vector(255 downto 0);
        
        -- Dynamic slice indices
        variable idx_low  : integer := 256;
        variable idx_high : integer := 511;
        variable idx_dest_low : integer := 512;
        variable idx_dest_high : integer := 767;
    begin
        -- ==========================================================
        -- Test 1: Vector initialization and bit operations (NOT, AND, OR, XOR)
        -- ==========================================================
        
        -- Initialize a with alternating bits starting with '1' (at index 0)
        -- Initialize b with alternating bits starting with '0' (at index 0)
        for i in 0 to SIZE-1 loop
            if i mod 2 = 0 then
                a(i) := '1';
                b(i) := '0';
            else
                a(i) := '0';
                b(i) := '1';
            end if;
        end loop;

        -- Verify initialization
        assert a(0) = '1' report "FAILED: a(0) should be '1'" severity failure;
        assert a(1) = '0' report "FAILED: a(1) should be '0'" severity failure;
        assert a(SIZE-1) = '0' report "FAILED: a(SIZE-1) should be '0'" severity failure;
        assert b(0) = '0' report "FAILED: b(0) should be '0'" severity failure;
        assert b(1) = '1' report "FAILED: b(1) should be '1'" severity failure;
        assert b(SIZE-1) = '1' report "FAILED: b(SIZE-1) should be '1'" severity failure;


        -- Bitwise NOT
        c := not a;
        assert c = b report "FAILED: not a should equal b" severity failure;

        -- Bitwise AND
        c := a and b;
        assert or(c) = '0' report "FAILED: a and b should be all 0s" severity failure;

        -- Bitwise OR
        c := a or b;
        assert and(c) = '1' report "FAILED: a or b should be all 1s" severity failure;

        -- Bitwise XOR
        c := a xor b;
        assert and(c) = '1' report "FAILED: a xor b should be all 1s" severity failure;

        -- ==========================================================
        -- Test 2: Slicing (static and dynamic bounds, slice assignment)
        -- ==========================================================
        
        -- Extract slice using static bounds
        sub_a := a(511 downto 256);
        assert sub_a(0) = '1' report "FAILED: sub_a(0) should be '1'" severity failure;
        assert sub_a(255) = '0' report "FAILED: sub_a(255) should be '0'" severity failure;

        -- Extract slice using dynamic bounds
        sub_a := a(idx_high downto idx_low);
        assert sub_a(0) = '1' report "FAILED: dynamic sub_a(0) should be '1'" severity failure;
        assert sub_a(255) = '0' report "FAILED: dynamic sub_a(255) should be '0'" severity failure;

        -- Assign slice using static bounds
        d := (others => '0');
        d(511 downto 256) := sub_a;
        assert d(511 downto 256) = sub_a report "FAILED: static slice assignment" severity failure;
        assert or(d(SIZE-1 downto 512)) = '0' report "FAILED: slice assignment upper bounds modification" severity failure;
        assert or(d(255 downto 0)) = '0' report "FAILED: slice assignment lower bounds modification" severity failure;

        -- Assign slice using dynamic bounds
        d := (others => '0');
        d(idx_dest_high downto idx_dest_low) := sub_a;
        assert d(767 downto 512) = sub_a report "FAILED: dynamic slice assignment" severity failure;
        assert or(d(SIZE-1 downto 768)) = '0' report "FAILED: dynamic slice assignment upper bounds modification" severity failure;
        assert or(d(511 downto 0)) = '0' report "FAILED: dynamic slice assignment lower bounds modification" severity failure;

        -- ==========================================================
        -- Test 3: Ripple Carry Arithmetic
        -- ==========================================================
        
        -- Ripple Carry Addition
        a := (others => '0');
        b := (others => '0');
        a(1000) := '1';
        b(1000) := '1';
        c := rca_add(a, b);
        assert c(1001) = '1' report "FAILED: RCA addition carry to 1001" severity failure;
        c(1001) := '0';
        assert or(c) = '0' report "FAILED: RCA addition other bits not 0" severity failure;

        -- Ripple Carry Subtraction
        a := (others => '0');
        b := (others => '0');
        a(2000) := '1';
        b(0) := '1';
        c := rca_sub(a, b);
        assert c(2000) = '0' report "FAILED: RCA subtraction bit 2000 should be 0" severity failure;
        assert and(c(1999 downto 0)) = '1' report "FAILED: RCA subtraction bits 1999 downto 0 should be 1" severity failure;
        assert or(c(SIZE-1 downto 2001)) = '0' report "FAILED: RCA subtraction upper bits should be 0" severity failure;

        -- ==========================================================
        -- Test 4: Slice Arithmetic via numeric_std_unsigned
        -- ==========================================================
        a := (others => '0');
        a(15 downto 0) := to_unsigned(1234, 16);
        a(31 downto 16) := to_unsigned(5678, 16);
        
        -- Slice addition
        assert to_integer(a(15 downto 0) + a(31 downto 16)) = 6912
          report "FAILED: slice addition" severity failure;
          
        -- Slice subtraction
        assert to_integer(a(31 downto 16) - a(15 downto 0)) = 4444
          report "FAILED: slice subtraction" severity failure;

        report "PASSED";
        wait;
    end process;
end architecture;
