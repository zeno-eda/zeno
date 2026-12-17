-- test_external_names.vhd
-- Tests VHDL-2008 external name syntax (<< signal .hier.path : type >>).
-- Translated from vhdl_2008/tb_external_names.vhd

entity dut_ext is
  port (
    clk : in bit
  );
end dut_ext;

architecture dut_arch of dut_ext is
  signal local_sig : bit;
begin
  proc : process is
  begin
    local_sig <= '0';
    wait for 50 ns;
    local_sig <= '1';
    wait;
  end process;
end dut_arch;

entity test_external_names is
end entity;

architecture arch of test_external_names is
  signal clk    : bit;
  signal tb_sig : bit;
begin
  dut_inst : entity work.dut_ext port map (clk => clk);

  process is
  begin
    -- Read an internal signal via the VHDL-2008 external name mechanism.
    tb_sig <= << signal .test_external_names.dut_inst.local_sig : bit >>;
    wait for 1 fs;
    -- At time 0 the DUT drives local_sig <= '0', so tb_sig should be '0'.
    assert tb_sig = '0'
      report "FAILED: external name should read '0' at time 0" severity failure;

    wait for 60 ns;
    -- Re-sample after the DUT has set local_sig <= '1'.
    tb_sig <= << signal .test_external_names.dut_inst.local_sig : bit >>;
    wait for 1 fs;
    assert tb_sig = '1'
      report "FAILED: external name should read '1' after 50 ns" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
