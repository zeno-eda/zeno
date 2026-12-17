library ieee;
use ieee.std_logic_1164.all;

entity test_record_array_slice_assign is
end entity;

architecture sim of test_record_array_slice_assign is
  type level_t is array (5 downto 0) of std_ulogic_vector(31 downto 0);
  type barrel_t is record
    lvl : level_t;
    sgn : std_ulogic;
  end record;

  signal barrel  : barrel_t;
  signal rs1_i   : std_ulogic_vector(31 downto 0) := x"000000FA";
  signal shamt_i : std_ulogic_vector(4 downto 0)  := "00001";
begin
  barrel.lvl(0) <= rs1_i;
  barrel.sgn    <= '0';

  barrel_shifter_gen:
  for i in 0 to 4 generate
    barrel.lvl(i + 1)(31 downto 32 - 2**i) <= (others => barrel.sgn) when (shamt_i(i) = '1')
                                         else barrel.lvl(i)(31 downto 32 - 2**i);
    barrel.lvl(i + 1)(31 - 2**i downto 0)  <= barrel.lvl(i)(31 downto 2**i) when (shamt_i(i) = '1')
                                         else barrel.lvl(i)(31 - 2**i downto 0);
  end generate;

  process
  begin
    wait for 10 ns;
    assert barrel.lvl(0) = x"000000FA" report "FAIL lvl(0)" severity failure;
    assert barrel.lvl(5) = x"0000007D" report "FAIL shift 1" severity failure;

    shamt_i <= "00101"; -- shift right by 5: 0x000000FA >> 5 = 0x00000007
    wait for 10 ns;
    assert barrel.lvl(5) = x"00000007" report "FAIL shift 5" severity failure;

    rs1_i   <= x"80000001";
    shamt_i <= "00010"; -- shift right by 2: 0x80000001 >> 2 = 0x20000000
    wait for 10 ns;
    assert barrel.lvl(5) = x"20000000" report "FAIL shift 2" severity failure;

    report "PASSED";
    wait;
  end process;
end architecture;
