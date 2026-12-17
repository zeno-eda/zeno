entity my_const is
    port (y : out integer);
end entity;

architecture arch2 of my_const is
begin
    y <= 2;
end architecture;

architecture arch1 of my_const is
begin
    y <= 1;
end architecture;

entity test_configuration is
end entity;

architecture struct of test_configuration is
    component my_const
        port (y : out integer);
    end component;
    signal s1, s2 : integer := 0;
begin
    U1: my_const port map (y => s1);
    U2: my_const port map (y => s2);

    process
    begin
        wait for 1 ps;
        assert s1 = 1 report "s1 is not 1. U1 not bound to arch1." severity failure;
        assert s2 = 2 report "s2 is not 2. U2 not bound to arch2." severity failure;
        report "PASSED";
        wait;
    end process;
end architecture;

configuration test_configuration_cfg of test_configuration is
    for struct
        for U1 : my_const
            use entity work.my_const(arch1);
        end for;
        for U2 : my_const
            use entity work.my_const(arch2);
        end for;
    end for;
end configuration;