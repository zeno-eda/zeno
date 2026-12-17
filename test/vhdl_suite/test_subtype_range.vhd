-- test_subtypes_range.vhd
library ieee, work;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_subtype_range is
  generic ( X : std_logic_vector(15 downto 0) := (others => '0') );
end entity;

architecture sim of test_subtype_range is	
  subtype val is signed(X'range);
  subtype mul is signed((val'high * 2) + 1 downto 0);
  signal a,b,c,d,e : val;
  signal m: mul;
begin

  a <= to_signed(1, a'length);
  b <= to_signed(2, b'length);
  c <= to_signed(3, c'length);
  d <= to_signed(4, d'length);
  e <= to_signed(5, e'length);

  m <= resize(a+b+c+d+e, m'length);

  process
  begin
    wait for 1 fs;
    assert m = 15 report "FAILED: m is not 15, it's " & integer'image(to_integer(m)) severity error; 
    
    report "PASSED: Subtypes and Ranges";
    wait;
  end process;
end architecture;
