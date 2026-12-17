-- LCS-2016-094a: Conditional Return Statement
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_094a
package pack094a is

    function isone(x : integer) return boolean ;

end package ;

package body pack094a is

    function isone(x : integer) return boolean is
    begin
        return true when x = 1 else false ;
    end function ;

end package body ;

--




use work.pack094a.all ;

entity test_094a_conditional_return is
end entity;

architecture tb of test_094a_conditional_return is
begin
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
