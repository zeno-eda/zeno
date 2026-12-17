-- LCS-2016-012: 'IMAGE and TO_STRING for composite types
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_012
entity e012 is
end entity ;

architecture arch of e012 is

    type rec_t is record
        a : integer ;
        b : bit_vector(7 downto 0) ;
        c : time ;
        d : integer_vector(0 to 4) ;
    end record ;

    signal rec : rec_t ;

begin

    tb : process
    begin
        assert rec'image      /= "" severity failure ;
        assert to_string(rec) /= "" severity failure ;
        wait ;
    end process ;

end architecture ;

--




entity test_012_image_to_string_composite is
end entity;

architecture tb of test_012_image_to_string_composite is
begin
  U_e012 : entity work.e012 ;
  test_runner: process is
  begin
    
    
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
