-- LCS-2016-072b: Function knows return vector size
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_072b
library ieee ;
use ieee.std_logic_1164.all ;

package pack072b is

    function resize(x : std_logic_vector) return rv_t of std_logic_vector ;

end package ;

package body pack072b is

    function resize(x : std_logic_vector) return rv_t of std_logic_vector is
        alias xa : std_logic_vector(x'length - 1 downto 0) is x ;
        variable rv : rv_t  := (others => '0') ;
        alias ra : std_logic_vector(rv'length - 1 downto 0) is rv ;
    begin
        if rv'length < x'length then
            ra(ra'left downto 0) := xa(ra'left downto 0) ;
        else
            if rv'length = 3 then report "rv'length before is 3"; else report "rv'length before is not 3"; end if;
            if rv(1) = '1' then report "rv(1) before is '1'"; else report "rv(1) before is '0'"; end if;
            if rv(2) = '1' then report "rv(2) before is '1'"; else report "rv(2) before is '0'"; end if;
            if rv(3) = '1' then report "rv(3) before is '1'"; else report "rv(3) before is '0'"; end if;
            ra(ra'left downto xa'left + 1) := (others => '0') ;
            if rv'length = 3 then report "rv'length after 1 is 3"; else report "rv'length after 1 is not 3"; end if;
            if rv(1) = '1' then report "rv(1) after 1 is '1'"; else report "rv(1) after 1 is '0'"; end if;
            if rv(2) = '1' then report "rv(2) after 1 is '1'"; else report "rv(2) after 1 is '0'"; end if;
            if rv(3) = '1' then report "rv(3) after 1 is '1'"; else report "rv(3) after 1 is '0'"; end if;
            ra(xa'left downto 0) := x ;
            if rv'length = 3 then report "rv'length after 2 is 3"; else report "rv'length after 2 is not 3"; end if;
            if rv(1) = '1' then report "rv(1) after 2 is '1'"; else report "rv(1) after 2 is '0'"; end if;
            if rv(2) = '1' then report "rv(2) after 2 is '1'"; else report "rv(2) after 2 is '0'"; end if;
            if rv(3) = '1' then report "rv(3) after 2 is '1'"; else report "rv(3) after 2 is '0'"; end if;
        end if ;
        return rv ;
    end function ;

end package body ;

--




use work.pack072b.all ;

library ieee;
use ieee.std_logic_1164.all;

entity test_072b_function_return_size is
end entity;

architecture tb of test_072b_function_return_size is
begin
  test_runner: process is
    variable v1 : std_logic_vector(1 to 3);
    variable v2 : std_logic_vector(1 to 0);
  begin
    
    

    v1 := resize("1010101");
    if v1(1) = '1' then report "v1(1) is '1'"; else report "v1(1) is '0'"; end if;
    if v1(2) = '1' then report "v1(2) is '1'"; else report "v1(2) is '0'"; end if;
    if v1(3) = '1' then report "v1(3) is '1'"; else report "v1(3) is '0'"; end if;
    assert v1 = std_logic_vector'("101") report "FAILED 1" severity failure;
    v2 := resize("1111");
    assert v2 = std_logic_vector'(1 to 0 => '0') report "FAILED 2" severity failure;
    v1 := resize("1");
    if v1(1) = '1' then report "v1(1) is '1'"; else report "v1(1) is '0'"; end if;
    if v1(2) = '1' then report "v1(2) is '1'"; else report "v1(2) is '0'"; end if;
    if v1(3) = '1' then report "v1(3) is '1'"; else report "v1(3) is '0'"; end if;
    assert v1 = std_logic_vector'("001") report "FAILED 3" severity failure;

    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
