entity counter_bit is
    port (
        clk   : in  boolean;
        rst   : in  boolean := false;
        count : out integer
    );
end entity;

architecture behavior of counter_bit is
begin
    process(clk, rst)
        variable v : integer := 0;
    begin
        if rst then
            v := 0;
        elsif clk'event and clk then
            v := v + 1;
        end if;
        count <= v;
    end process;
end architecture;

entity test_structural_named is
end entity;

architecture sim of test_structural_named is
    signal c1, c2, c3 : integer;
    signal clk : boolean := false;
    signal rst : boolean := false;

    component counter_bit is
        port (
            clk   : in  boolean;
            rst   : in  boolean := false;
            count : out integer
        );
    end component;

begin
    -- 1. Positional association
    inst1: counter_bit port map (clk, rst, c1);

    -- 2. Named association (out of order)
    inst2: counter_bit port map (count => c2, rst => rst, clk => clk);

    -- 3. Named association with default
    inst3: counter_bit port map (count => c3, clk => clk); -- rst uses default false

    process
    begin
        wait for 10 fs;
        clk <= true;
        wait for 10 fs;
        assert c1 = 1 report "FAIL 1" severity error;
        assert c2 = 1 report "FAIL 2" severity error;
        assert c3 = 1 report "FAIL 3" severity error;
        
        report "PASSED: Structural named association and defaults";
        wait;
    end process;
end architecture;
