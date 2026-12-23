-- test_generate_perf.vhd
-- Performance test for generate loop elaboration
-- Mimics neorv32's structure: nested generates, many instantiations, assertions

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

-- Simple component to instantiate many times
entity perf_comp is
  generic (
    G_WIDTH : natural := 32;
    G_ID    : natural := 0
  );
  port (
    clk   : in  std_ulogic;
    rst   : in  std_ulogic;
    din   : in  std_ulogic_vector(G_WIDTH-1 downto 0);
    dout  : out std_ulogic_vector(G_WIDTH-1 downto 0)
  );
end entity;

architecture rtl of perf_comp is
  signal reg : std_ulogic_vector(G_WIDTH-1 downto 0);
begin
  process(clk, rst)
  begin
    if rst = '1' then
      reg <= (others => '0');
    elsif rising_edge(clk) then
      reg <= din;
    end if;
  end process;
  dout <= reg;
end architecture;

-- Mid-level component with generate loops
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity perf_mid is
  generic (
    G_NUM_INST : natural := 8
  );
  port (
    clk  : in  std_ulogic;
    rst  : in  std_ulogic;
    din  : in  std_ulogic_vector(31 downto 0);
    dout : out std_ulogic_vector(31 downto 0)
  );
end entity;

architecture rtl of perf_mid is
  signal regs : std_ulogic_vector(31 downto 0);
begin
  -- Multiple instantiations with different generics
  gen_inst: for i in 0 to G_NUM_INST-1 generate
    u_comp: entity work.perf_comp
      generic map (
        G_WIDTH => 32,
        G_ID    => i
      )
      port map (
        clk  => clk,
        rst  => rst,
        din  => din,
        dout => regs
      );
  end generate;

  -- Many static assertions like neorv32 config_checks
  gen_assert: for i in 0 to G_NUM_INST-1 generate
    assert false report "PERF_MID: Instance " & integer'image(i) & " elaborated" severity note;
  end generate;

  process(clk, rst)
  begin
    if rst = '1' then
      regs <= (others => '0');
    elsif rising_edge(clk) then
      regs <= din;
    end if;
  end process;
  dout <= regs;
end architecture;

-- Another component for deeper hierarchy
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity perf_low is
  generic (
    G_NUM : natural := 4
  );
  port (
    clk  : in  std_ulogic;
    rst  : in  std_ulogic;
    din  : in  std_ulogic_vector(31 downto 0);
    dout : out std_ulogic_vector(31 downto 0)
  );
end entity;

architecture rtl of perf_low is
  signal regs : std_ulogic_vector(31 downto 0);
begin
  gen_inst: for i in 0 to G_NUM-1 generate
    u_comp: entity work.perf_comp
      generic map (G_WIDTH => 32, G_ID => i)
      port map (clk => clk, rst => rst, din => din, dout => regs);
  end generate;
  process(clk, rst)
  begin
    if rst = '1' then regs <= (others => '0');
    elsif rising_edge(clk) then regs <= din; end if;
  end process;
  dout <= regs;
end architecture;

-- Top-level with many nested generate loops
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity test_generate_perf is
  generic (
    G_OUTER_LOOPS  : natural := 6;
    G_MIDDLE_LOOPS : natural := 4;
    G_INNER_LOOPS  : natural := 3
  );
end entity;

architecture sim of test_generate_perf is
  signal clk   : std_ulogic := '0';
  signal rst   : std_ulogic := '1';
  signal din   : std_ulogic_vector(31 downto 0) := (others => '0');
  signal dout  : std_ulogic_vector(31 downto 0);
begin
  clk <= not clk after 5 ns;
  rst <= '0' after 10 ns;

  -- Three levels of nested generate loops like neorv32
  gen_outer: for i in 0 to G_OUTER_LOOPS-1 generate
    gen_middle: for j in 0 to G_MIDDLE_LOOPS-1 generate
      gen_inner: for k in 0 to G_INNER_LOOPS-1 generate
        u_mid: entity work.perf_mid
          generic map (G_NUM_INST => 4)
          port map (clk => clk, rst => rst, din => din, dout => dout);
      end generate;
    end generate;
  end generate;

  -- Another set of nested generates for perf_low
  gen_outer2: for i in 0 to G_OUTER_LOOPS-1 generate
    gen_middle2: for j in 0 to G_MIDDLE_LOOPS-1 generate
      u_low: entity work.perf_low
        generic map (G_NUM => 4)
        port map (clk => clk, rst => rst, din => din, dout => dout);
    end generate;
  end generate;

  -- Many static assertions like neorv32 config_checks
  gen_assert_outer: for i in 0 to G_OUTER_LOOPS-1 generate
    gen_assert_middle: for j in 0 to G_MIDDLE_LOOPS-1 generate
      assert false report "TEST: Outer=" & integer'image(i) & " Middle=" & integer'image(j) severity note;
    end generate;
  end generate;

  process
  begin
    wait for 50 ns;
    report "PASSED: Generate performance test";
    wait;
  end process;
end architecture;
