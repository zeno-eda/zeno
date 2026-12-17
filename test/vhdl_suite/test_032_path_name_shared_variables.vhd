-- LCS-2016-032: PATH_NAME and Shared Variables and Subprograms
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_032
-- REVIEW
package pack032 is

    type type_t is protected
        procedure increment ;
    end protected ;

end package ;

package body pack032 is

    type type_t is protected body
        variable value : natural ;
        procedure increment is
            constant vpath : string := value'path_name ;
            constant vinst : string := value'instance_name ;
        begin
            assert vpath = ":test_032_path_name_shared_variables:u_e032:tb:t:value" report vpath severity failure ;
            assert vinst = ":test_032_path_name_shared_variables(tb):u_e032@e032(arch):tb:t:value" report vinst severity failure ;
            value := value + 1 ;
        end procedure ;
    end protected body ;

end package body ;

entity e032 is
end entity ;

architecture arch of e032 is

begin

    tb : process
        variable t : work.pack032.type_t ;
    begin
        t.increment ;
        wait ;
    end process ;

end architecture ;

--




entity test_032_path_name_shared_variables is
end entity;

architecture tb of test_032_path_name_shared_variables is
begin
  U_e032 : entity work.e032 ;
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
