-- LCS-2016-082: Empty Record
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_082

package pack082 is

    type rec is record
    end record ;

end package;

--




use work.pack082.all ;

entity test_082_empty_record is
end entity;

architecture tb of test_082_empty_record is
begin
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
