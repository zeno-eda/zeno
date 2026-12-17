-- test_shift_operators.vhd
entity test_shift_operators is
end entity;

architecture sim of test_shift_operators is
    signal v : bit_vector(0 to 3) := "1100";
    signal sll_v, srl_v, sla_v, sra_v, rol_v, ror_v : bit_vector(0 to 3);
begin
    process
    begin
        sll_v <= v sll 1; -- 1000
        srl_v <= v srl 1; -- 0110
        sla_v <= v sla 1; -- 1000
        sra_v <= v sra 1; -- 1110
        rol_v <= v rol 1; -- 1001
        ror_v <= v ror 1; -- 0110
        
        wait for 1 fs;
        
        assert sll_v = "1000" report "FAILED: sll" severity error;
        assert srl_v = "0110" report "FAILED: srl" severity error;
        assert sla_v = "1000" report "FAILED: sla" severity error;
        assert sra_v = "1110" report "FAILED: sra" severity error;
        assert rol_v = "1001" report "FAILED: rol" severity error;
        assert ror_v = "0110" report "FAILED: ror" severity error;
        
        report "PASSED: Shift operators";
        wait;
    end process;
end architecture;
