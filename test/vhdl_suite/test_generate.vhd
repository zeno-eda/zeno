-- test_generate.vhd
entity test_generate is
end entity;

architecture sim of test_generate is
    signal inputs : bit_vector(0 to 3) := "1010";
    signal outputs : bit_vector(0 to 3);
    constant condition : boolean := true;
    signal conditional_out : bit;
begin
    -- For generate
    gen_for: for i in 0 to 3 generate
        outputs(i) <= not inputs(i);
    end generate;
    
    -- If generate
    gen_if: if condition generate
        conditional_out <= '1';
    end generate;
    
    process
    begin
        wait for 1 fs;
        assert outputs = "0101" report "FAILED: For generate" severity error;
        assert conditional_out = '1' report "FAILED: If generate" severity error;
        report "PASSED: Generate statements";
        wait;
    end process;
end architecture;
