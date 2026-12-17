-- LCS-2016-033: Composition with Protected Types
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_033
package pack033 is

    type sometype_t is protected
        procedure write(x : string) ;
    end protected ;

    type test_t is protected
        private variable name : sometype_t ;
        alias write is name.write[string] ;
    end protected ;

end package ;

--




use work.pack033.all ;

entity test_033_composition_protected_types is
end entity;

architecture tb of test_033_composition_protected_types is
begin
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
