-- 64-bit Maximal-Length Fibonacci LFSR
-- Polynomial: x^64 + x^63 + x^61 + x^60 + 1 (0-based taps: 63, 62, 60, 59)

library ieee;
use ieee.std_logic_1164.all;

entity lfsr64 is
    generic (
        SEED : std_logic_vector(63 downto 0) := x"0123456789ABCDEF"
    );
    port (
        clk  : in  std_logic;
        rst  : in  std_logic;
        en   : in  std_logic;
        q    : out std_logic_vector(63 downto 0)
    );
end entity lfsr64;

architecture rtl of lfsr64 is
    signal state : std_logic_vector(63 downto 0) := SEED;
begin
    process(clk)
        variable fb : std_logic;
    begin
        if rising_edge(clk) then
            if rst = '1' then
                state <= SEED;
            elsif en = '1' then
                fb := state(63) xor state(62) xor state(60) xor state(59);
                state <= state(62 downto 0) & fb;
            end if;
        end if;
    end process;

    q <= state;
end architecture rtl;
