


library ieee;
use ieee.numeric_std.all;

entity test_reading_function_return_value is
end entity;

architecture tb of test_reading_function_return_value is
begin
  main: process
    function meaning_of_life return return_value of unsigned is
    begin
      return to_unsigned(42, return_value'length);
    end function;

    variable the_answer : unsigned(7 downto 0);
  begin
    

    the_answer := meaning_of_life;
    assert the_answer = 42 report "FAILED: " & "for meaning of life" severity failure;
    
    wait for 10 fs;
    report "PASSED";
    wait;
  end process;
end architecture tb;
