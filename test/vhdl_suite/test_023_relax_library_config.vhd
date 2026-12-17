-- test_023_relax_library_config.vhd
-- LCS-2016-023: Relax Library Requirement on Configurations
-- http://www.eda-twiki.org/cgi-bin/view.cgi/P1076/LCS2016_023
-- TODO

entity test_023_relax_library_config is
end entity;

architecture passed_arch of test_023_relax_library_config is
begin
  process is
  begin
    report "PASSED";
    wait;
  end process;
end architecture;

architecture failed_arch of test_023_relax_library_config is
begin
  process is
  begin
    assert false report "FAILED: LCS-2016-023: Relax Library Requirement on Configurations" severity failure;
    wait;
  end process;
end architecture;

configuration test_023_cfg of my_lib.test_023_relax_library_config is
  for passed_arch
  end for;
end configuration;
