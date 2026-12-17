-- test_generic_subprograms.vhd
entity test_generic_subprograms is
end entity;

architecture sim of test_generic_subprograms is
    -- Generic procedure (VHDL-2019 syntax)
    procedure scale_val generic (FACTOR : integer) (val : in integer; res : out integer) is
    begin
        res := val * FACTOR;
    end procedure;
begin
    process
        variable val : integer;
    begin
        scale_val generic map (FACTOR => 3) (15, val);
        assert val = 45 report "FAIL: generic subprogram call" severity error;

        report "PASSED: Generic Subprograms";
        wait;
    end process;
end architecture;
