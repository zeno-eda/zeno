-- test_vec_clock_guard.vhd
-- Regression test: synchronous processes clock-gated on scalar std_logic / bit
-- signals extracted by indexing unboxed std_logic_vector / bit_vector buses
-- across component port maps (TagLogic / TagBit vs elaborated VEnum guards).

library ieee;
use ieee.std_logic_1164.all;

entity vec_guard_leaf is
    port (
        clk   : in  std_logic;
        we    : in  std_logic;
        bwe   : in  bit;
        din   : in  integer;
        q_out : out integer := 0;
        b_out : out integer := 0
    );
end entity vec_guard_leaf;

architecture rtl of vec_guard_leaf is
begin
    process(clk)
    begin
        if rising_edge(clk) then
            if we = '1' then
                q_out <= din;
            end if;
        end if;
    end process;

    process(clk)
    begin
        if rising_edge(clk) then
            if bwe = '1' then
                b_out <= din + 100;
            end if;
        end if;
    end process;
end architecture rtl;

library ieee;
use ieee.std_logic_1164.all;

entity test_vec_clock_guard is
end entity test_vec_clock_guard;

architecture tb of test_vec_clock_guard is
    type int_arr_t is array (0 to 2) of integer;
    signal clk     : std_logic := '0';
    signal we_vec  : std_logic_vector(2 downto 0) := "000";
    signal bwe_vec : bit_vector(2 downto 0) := "000";
    signal din     : integer := 0;
    signal q_arr   : int_arr_t := (others => 0);
    signal b_arr   : int_arr_t := (others => 0);
begin
    clk <= not clk after 5 ns;

    gen_leaves : for i in 0 to 2 generate
        u_leaf : entity work.vec_guard_leaf
            port map (
                clk   => clk,
                we    => we_vec(i),
                bwe   => bwe_vec(i),
                din   => din,
                q_out => q_arr(i),
                b_out => b_arr(i)
            );
    end generate gen_leaves;

    process
    begin
        wait for 2 ns;
        din     <= 42;
        we_vec  <= "010";
        bwe_vec <= "100";
        wait for 10 ns;
        assert q_arr(0) = 0 and q_arr(1) = 42 and q_arr(2) = 0
            report "FAILED step 1 std_logic guard: q="
                & integer'image(q_arr(0)) & "," & integer'image(q_arr(1)) & "," & integer'image(q_arr(2))
            severity failure;
        assert b_arr(0) = 0 and b_arr(1) = 0 and b_arr(2) = 142
            report "FAILED step 1 bit guard: b="
                & integer'image(b_arr(0)) & "," & integer'image(b_arr(1)) & "," & integer'image(b_arr(2))
            severity failure;

        din     <= 77;
        we_vec  <= "001";
        bwe_vec <= "000";
        wait for 10 ns;
        assert q_arr(0) = 77 and q_arr(1) = 42 and q_arr(2) = 0
            report "FAILED step 2 std_logic guard: q="
                & integer'image(q_arr(0)) & "," & integer'image(q_arr(1)) & "," & integer'image(q_arr(2))
            severity failure;
        assert b_arr(0) = 0 and b_arr(1) = 0 and b_arr(2) = 142
            report "FAILED step 2 bit guard should stay disabled"
            severity failure;

        report "PASSED";
        wait;
    end process;
end architecture tb;
