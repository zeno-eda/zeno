-- test_alu.vhd
entity test_alu is
end entity;

architecture sim of test_alu is
    signal a : integer := 10;
    signal b : integer := 5;
    signal sum : integer;
    signal prod : integer;
begin
    sum <= a + b;
    prod <= a * b;
    process
    begin
        wait for 10 fs;
        assert sum = 15 report "FAILED: ALU Add" severity error;
        assert prod = 50 report "FAILED: ALU Mul" severity error;
        report "PASSED: ALU math operators";
        wait;
    end process;
end architecture;
