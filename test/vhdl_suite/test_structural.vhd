-- test_structural.vhd
entity full_adder is
  port (
    a, b, cin : in bit;
    s, cout   : out bit
  );
end entity;
architecture rtl of full_adder is
begin
  s <= a xor b xor cin;
  cout <= (a and b) or (a and cin) or (b and cin);
end architecture;

entity rca is
  generic (WIDTH : integer := 4);
  port (
    a, b : in bit_vector(WIDTH-1 downto 0);
    cin  : in bit;
    s    : out bit_vector(WIDTH-1 downto 0);
    cout : out bit
  );
end entity;
architecture rtl of rca is
  component full_adder is
    port (a, b, cin : in bit; s, cout : out bit);
  end component;
  signal c : bit_vector(WIDTH downto 0);
begin
  c(0) <= cin;
  gen_adders: for i in 0 to WIDTH-1 generate
    fa: full_adder port map (
      a => a(i),
      b => b(i),
      cin => c(i),
      s => s(i),
      cout => c(i+1)
    );
  end generate;
  cout <= c(WIDTH);
end architecture;

entity test_structural is
end entity;
architecture sim of test_structural is
  signal a, b, s : bit_vector(3 downto 0);
  signal cin, cout : bit;
begin
  dut: entity work.rca generic map (WIDTH => 4) port map (a, b, cin, s, cout);
  process begin
    a <= "0101"; -- 5
    b <= "0011"; -- 3
    cin <= '0';
    wait for 10 fs;
    assert s = "1000" report "FAILED: RCA sum" severity error;
    assert cout = '0' report "FAILED: RCA carry" severity error;
    
    a <= "1111";
    b <= "0001";
    cin <= '0';
    wait for 10 fs;
    assert s = "0000" report "FAILED: RCA overflow sum" severity error;
    assert cout = '1' report "FAILED: RCA overflow carry" severity error;
    
    report "PASSED: Structural Hierarchy & Generate Loops";
    wait;
  end process;
end architecture;
