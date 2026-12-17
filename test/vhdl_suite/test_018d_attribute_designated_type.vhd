-- LCS-2016-018d: New attribute - 'DESGINATED_TYPE
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_018d
package pack018d is

    subtype ac_type is std.textio.line'designated_subtype ;
    subtype ft_type is std.textio.text'designated_subtype ;

end package ;

--




use work.pack018d.all ;

entity test_018d_attribute_designated_type is
end entity;

architecture tb of test_018d_attribute_designated_type is
begin
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
