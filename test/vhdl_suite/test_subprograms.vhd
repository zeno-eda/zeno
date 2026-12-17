-- test_subprograms.vhd
entity test_subprograms is
end entity;

architecture sim of test_subprograms is
  function factorial(n : integer) return integer is
  begin
    if n <= 1 then
      return 1;
    else
      return n * factorial(n - 1);
    end if;
  end function;

  function is_even(n : integer) return boolean is
  begin
    return (n rem 2) = 0;
  end function;

begin
  process
    variable f5 : integer;
    variable f0 : integer;
    variable e4 : boolean;
    variable e5 : boolean;
  begin
    f5 := factorial(5);
    f0 := factorial(0);
    e4 := is_even(4);
    e5 := is_even(5);
    
    wait for 10 fs;
    
    assert f5 = 120 report "FAILED: factorial(5)" severity error;
    assert f0 = 1 report "FAILED: factorial(0)" severity error;
    assert e4 = true report "FAILED: is_even(4)" severity error;
    assert e5 = false report "FAILED: is_even(5)" severity error;
    
    report "PASSED: Subprograms and Recursion";
    wait;
  end process;
end architecture;