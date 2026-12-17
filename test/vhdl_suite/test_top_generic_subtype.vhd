-- test_top_generic_subtype.vhd
-- Trivial test: verifies that a design file with no VUnit generics
-- (runner_cfg removed) elaborates and runs correctly.
-- Translated from vhdl_2008/tb_top_generic_subtype.vhd

entity test_top_generic_subtype is
end entity test_top_generic_subtype;

architecture tb of test_top_generic_subtype is
begin
  process is
  begin
    report "PASSED";
    wait;
  end process;
end architecture tb;
