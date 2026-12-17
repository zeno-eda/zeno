-- test_bit_string_literals.vhd
-- IEEE 1076-2008 15.8 - Bit string literals
-- Tests sized and sign-extended bit string literal forms (hex, binary, octal, decimal).
-- Translated from vhdl_2008/tb_bit_string_literals.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_bit_string_literals is
end entity test_bit_string_literals;

architecture tb of test_bit_string_literals is
begin
  process is
    variable value : std_logic_vector(5 downto 0) := "000000";
  begin
    -- Hex width
    value := 6x"0f";
    assert value = std_logic_vector'("001111")
      report "FAILED: 6x""0f"" downsize" severity failure;

    value := 6x"5";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6x""5"" upsize" severity failure;

    value := 6Sx"a";
    assert value = std_logic_vector'("111010")
      report "FAILED: 6Sx""a"" signed extension" severity failure;

    value := 6Ux"a";
    assert value = std_logic_vector'("001010")
      report "FAILED: 6Ux""a"" unsigned extension" severity failure;

    -- Binary width
    value := 6b"0000_0101";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6b""0000_0101"" downsize" severity failure;

    value := 6b"0101";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6b""0101"" upsize" severity failure;

    value := 6Sb"101";
    assert value = std_logic_vector'("111101")
      report "FAILED: 6Sb""101"" signed extension" severity failure;

    value := 6Ub"101";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6Ub""101"" unsigned extension" severity failure;

    -- Octal width
    value := 6o"075";
    assert value = std_logic_vector'("111101")
      report "FAILED: 6o""075"" downsize" severity failure;

    value := 6o"5";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6o""5"" upsize" severity failure;

    value := 6So"5";
    assert value = std_logic_vector'("111101")
      report "FAILED: 6So""5"" signed extension" severity failure;

    value := 6Uo"5";
    assert value = std_logic_vector'("000101")
      report "FAILED: 6Uo""5"" unsigned extension" severity failure;

    -- Decimal width
    value := 6d"063";
    assert value = std_logic_vector'("111111")
      report "FAILED: 6d""063"" downsize" severity failure;

    value := 6d"9";
    assert value = std_logic_vector'("001001")
      report "FAILED: 6d""9"" upsize" severity failure;

    -- Meta values
    value := 6b"XX0";
    assert value = std_logic_vector'("000XX0")
      report "FAILED: 6b""XX0"" meta value X" severity failure;

    value := 6b"UU0";
    assert value = std_logic_vector'("000UU0")
      report "FAILED: 6b""UU0"" meta value U" severity failure;

    value := 6b"HH0";
    assert value = std_logic_vector'("000HH0")
      report "FAILED: 6b""HH0"" meta value H" severity failure;

    value := 6b"LL0";
    assert value = std_logic_vector'("000LL0")
      report "FAILED: 6b""LL0"" meta value L" severity failure;

    value := 6b"--0";
    assert value = std_logic_vector'("000--0")
      report "FAILED: 6b""--0"" meta value -" severity failure;

    value := 6b"ZZ0";
    assert value = std_logic_vector'("000ZZ0")
      report "FAILED: 6b""ZZ0"" meta value Z" severity failure;

    value := 6b"WW0";
    assert value = std_logic_vector'("000WW0")
      report "FAILED: 6b""WW0"" meta value W" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
