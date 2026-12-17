-- LCS-2016-071a: Extra optional semicolon at the end of interface_list
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_071a
entity e071a is
  generic ( g : in natural ; ) ;
  port (
    a   :   in  bit ;
    b   :   out integer ;
  ) ;
end entity ;

architecture test of e071a is
  component comp is
    port ( x : in bit ; ) ;
  end component;

  procedure proc ( p : in integer ; ) is
  begin
  end procedure ;
begin
end architecture;

--




entity test_071a_optional_semicolon is
end entity;

architecture tb of test_071a_optional_semicolon is
  constant g : natural := 10;
  signal a : bit ;
  signal b : integer ;
begin
  U_e071a : entity work.e071a
    generic map (
      g => g
    ) port map (
      a => a,
      b => b
    ) ;
  test_runner: process is
  begin
    wait for 10 fs;
    report "PASSED";
    wait;
  end process test_runner;
end architecture tb;
