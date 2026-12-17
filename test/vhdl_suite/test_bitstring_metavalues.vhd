-- test_bitstring_metavalues.vhd
-- Verifies VHDL-2008 metavalues ('U','X','Z','W','L','H','-') in binary,
-- octal, and hexadecimal bit string literals.

library ieee;
use ieee.std_logic_1164.all;

entity test_bitstring_metavalues is
end entity test_bitstring_metavalues;

architecture sim of test_bitstring_metavalues is
    constant c_hex_x    : std_ulogic_vector(63 downto 0) := x"XXXXXXXXXXXXXXXX";
    constant c_hex_mix  : std_ulogic_vector(15 downto 0) := x"A_Z-U";
    constant c_hex_pad  : std_ulogic_vector(11 downto 0) := 12Sx"X";
    constant c_hex_zpad : std_ulogic_vector(11 downto 0) := 12x"X";
    constant c_hex_meta : std_ulogic_vector(15 downto 0) := x"WLH-";
    constant c_oct_mix  : std_ulogic_vector(11 downto 0) := o"7_XZU";
    constant c_bin_mix  : std_ulogic_vector(8 downto 0)  := b"01uxzwlh-";
begin
    process
    begin
        wait for 1 ns;

        assert c_hex_x = (63 downto 0 => 'X')
            report "FAILED: x""XXXXXXXXXXXXXXXX"" mismatch" severity failure;

        assert c_hex_mix(15 downto 12) = "1010"
            report "FAILED: c_hex_mix top nibble" severity failure;
        assert c_hex_mix(11 downto 8) = "ZZZZ"
            report "FAILED: c_hex_mix Z nibble" severity failure;
        assert c_hex_mix(7 downto 4) = "----"
            report "FAILED: c_hex_mix - nibble" severity failure;
        assert c_hex_mix(3 downto 0) = "UUUU"
            report "FAILED: c_hex_mix U nibble" severity failure;

        assert c_hex_pad = (11 downto 0 => 'X')
            report "FAILED: 12Sx""X"" signed extension mismatch" severity failure;
        assert c_hex_zpad = "00000000XXXX"
            report "FAILED: 12x""X"" zero-extension mismatch" severity failure;

        assert c_hex_meta(15 downto 12) = "WWWW"
            report "FAILED: c_hex_meta W nibble" severity failure;
        assert c_hex_meta(11 downto 8) = "LLLL"
            report "FAILED: c_hex_meta L nibble" severity failure;
        assert c_hex_meta(7 downto 4) = "HHHH"
            report "FAILED: c_hex_meta H nibble" severity failure;

        assert c_oct_mix(11 downto 9) = "111"
            report "FAILED: c_oct_mix 7 digit" severity failure;
        assert c_oct_mix(8 downto 6) = "XXX"
            report "FAILED: c_oct_mix X digit" severity failure;
        assert c_oct_mix(5 downto 3) = "ZZZ"
            report "FAILED: c_oct_mix Z digit" severity failure;
        assert c_oct_mix(2 downto 0) = "UUU"
            report "FAILED: c_oct_mix U digit" severity failure;

        assert c_bin_mix = "01UXZWLH-"
            report "FAILED: c_bin_mix lowercase metavalues" severity failure;

        report "PASSED: test_bitstring_metavalues";
        wait;
    end process;
end architecture sim;
