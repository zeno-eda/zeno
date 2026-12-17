-- test_block_config_use_clause.vhd
-- Verifies block config use-clauses and minimal component config forms.

package block_cfg_pkg is
    constant CFG_VAL : integer := 42;
end package block_cfg_pkg;

entity sub_worker is
    port (y : out integer);
end entity sub_worker;

architecture rtl of sub_worker is
begin
    y <= 10;
end architecture rtl;

architecture fast of sub_worker is
begin
    y <= 99;
end architecture fast;

entity test_block_config_use_clause is
end entity test_block_config_use_clause;

architecture struct of test_block_config_use_clause is
    component sub_worker is
        port (y : out integer);
    end component sub_worker;

    signal s1, s2 : integer := 0;
begin
    U1: sub_worker port map (y => s1);
    U2: sub_worker port map (y => s2);

    process
    begin
        wait for 1 ns;
        -- U1 was explicitly bound to fast architecture (y = 99)
        assert s1 = 99 report "FAILED: U1 not bound to fast architecture" severity failure;
        -- U2 used minimal component specification and defaults to rtl (y = 10)
        assert s2 = 10 report "FAILED: U2 default architecture binding" severity failure;

        report "PASSED: test_block_config_use_clause";
        wait;
    end process;
end architecture struct;

configuration test_block_config_use_clause_cfg of test_block_config_use_clause is
    for struct
        use work.block_cfg_pkg.all; -- use clause inside block block-config
        for U1 : sub_worker
            use entity work.sub_worker(fast);
        end for;
        for U2 : sub_worker end for; -- minimal component binding without indication
    end for;
end configuration test_block_config_use_clause_cfg;
