-- LCS-2016-055a: Syntax regularization - component declarations
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_055a
package pack055a is

    component test is
      port (
        x   :   bit_vector ;
        y   :   integer ;
      ) ;
    end ;

end package ;

--




use work.pack055a.all ;

entity test_055a_component_decls is
end entity;

architecture tb of test_055a_component_decls is
begin
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
