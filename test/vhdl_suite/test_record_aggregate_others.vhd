-- test_record_aggregate_others.vhd
-- Verifies 'others =>' associations inside static and dynamic record aggregates,
-- including nested array aggregates such as 'others => (others => ''0'')'.

library ieee;
use ieee.std_logic_1164.all;

entity test_record_aggregate_others is
end entity test_record_aggregate_others;

architecture sim of test_record_aggregate_others is
    type wishbone_slave_out is record
        dat   : std_ulogic_vector(31 downto 0);
        ack   : std_ulogic;
        stall : std_ulogic;
    end record;

    constant c_slave_init : wishbone_slave_out := (
        ack   => '0',
        stall => '1',
        others => (others => '0')
    );

    type pair_rec_t is record
        a : std_ulogic;
        b : std_ulogic;
        c : std_ulogic;
    end record;

    constant c_pair_init : pair_rec_t := (b => '0', others => '1');

    signal s_slave : wishbone_slave_out := c_slave_init;
    signal s_pair  : pair_rec_t := c_pair_init;
begin
    process
        variable v_dyn : wishbone_slave_out;
    begin
        wait for 1 ns;

        assert s_slave.ack = '0'
            report "FAILED: static s_slave.ack" severity failure;
        assert s_slave.stall = '1'
            report "FAILED: static s_slave.stall" severity failure;
        assert s_slave.dat = x"00000000"
            report "FAILED: static s_slave.dat others" severity failure;

        assert s_pair.a = '1' and s_pair.b = '0' and s_pair.c = '1'
            report "FAILED: static s_pair others" severity failure;

        -- Dynamic record aggregate with others
        s_slave <= (ack => '1', stall => '0', others => (others => '1'));
        v_dyn := (ack => '1', stall => '0', others => (others => '0'));
        s_pair <= (a => '0', others => '1');
        wait for 1 ns;

        assert s_slave.ack = '1' and s_slave.stall = '0'
            report "FAILED: dynamic s_slave control bits" severity failure;
        assert s_slave.dat = x"FFFFFFFF"
            report "FAILED: dynamic s_slave.dat others" severity failure;
        assert v_dyn.dat = x"00000000" and v_dyn.ack = '1' and v_dyn.stall = '0'
            report "FAILED: variable dynamic record others" severity failure;
        assert s_pair.a = '0' and s_pair.b = '1' and s_pair.c = '1'
            report "FAILED: dynamic s_pair others" severity failure;

        report "PASSED: test_record_aggregate_others";
        wait;
    end process;
end architecture sim;
