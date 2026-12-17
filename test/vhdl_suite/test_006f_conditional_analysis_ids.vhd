-- LCS-2016-006f: Expose standard conditional analysis identifiers
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_006f
use std.env.all ;

entity e006f is
end entity ;

architecture arch of e006f is

begin

    tb : process
    begin
        assert VHDL_VERSION /= "" severity failure ;
        assert TOOL_TYPE    /= "" severity failure ;
        assert TOOL_VENDOR  /= "" severity failure ;
        assert TOOL_NAME    /= "" severity failure ;
        assert TOOL_EDITION /= "" severity failure ;
        assert TOOL_VERSION /= "" severity failure ;
        wait ;
    end process ;

end architecture ;

--




entity test_006f_conditional_analysis_ids is
end entity;

architecture tb of test_006f_conditional_analysis_ids is
begin
  U_e006f : entity work.e006f ;
  test_runner: process is
  begin
    
    
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
