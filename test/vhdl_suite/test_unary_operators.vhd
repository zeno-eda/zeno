-- test_unary_operators.vhd
-- Tests VHDL-2008 unary reduction operators:
--   or(vec), and(vec), nor(vec), nand(vec), xor(vec), xnor(vec)
-- Translated from vhdl_2008/tb_unary_operators.vhd

library ieee;
use ieee.std_logic_1164.all;

entity test_unary_operators is
end entity test_unary_operators;

architecture tb of test_unary_operators is
  function check_unary(x : std_logic_vector(2 downto 0)) return std_logic is
    variable vec : std_logic_vector(1 downto 0) := "11";
  begin
    case x is
      when "000" => return or(vec);   -- or "11"  = '1'
      when "001" => return and(vec);  -- and "11" = '1'
      when "010" => return nor(vec);  -- nor "11" = '0'
      when "011" => return nand(vec); -- nand "11"= '0'
      when "100" => return xor(vec);  -- xor "11" = '0' (even number of 1s)
      when "101" => return xnor(vec); -- xnor "11"= '1'
      when others => return 'X';
    end case;
  end function;
begin
  process is
  begin
    assert check_unary("000") = '1'
      report "FAILED: or(""11"") should be '1'" severity failure;
    assert check_unary("001") = '1'
      report "FAILED: and(""11"") should be '1'" severity failure;
    assert check_unary("010") = '0'
      report "FAILED: nor(""11"") should be '0'" severity failure;
    assert check_unary("011") = '0'
      report "FAILED: nand(""11"") should be '0'" severity failure;
    assert check_unary("100") = '0'
      report "FAILED: xor(""11"") should be '0'" severity failure;
    assert check_unary("101") = '1'
      report "FAILED: xnor(""11"") should be '1'" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture tb;
