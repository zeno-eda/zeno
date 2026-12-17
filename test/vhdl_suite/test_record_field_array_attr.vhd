-- test_record_field_array_attr.vhd
-- Verifies array attributes ('left, 'right, 'low, 'high, 'length, 'range)
-- applied to record fields (signals and constants) in subtype bounds and expressions.

library ieee;
use ieee.std_logic_1164.all;

entity test_record_field_array_attr is
end entity test_record_field_array_attr;

architecture sim of test_record_field_array_attr is
    type wb_io_t is record
        adr : std_ulogic_vector(29 downto 0);
        dat : std_ulogic_vector(31 downto 0);
        sel : std_ulogic_vector(3 downto 0);
    end record;

    type nested_rec_t is record
        io : wb_io_t;
    end record;

    constant c_io : wb_io_t := (
        adr => (others => '0'),
        dat => (others => '0'),
        sel => (others => '0')
    );

    signal wb_out     : wb_io_t := c_io;
    signal nested     : nested_rec_t := (io => c_io);
    signal data_copy  : std_ulogic_vector(wb_out.dat'left downto 0) := (others => '0');
    signal sel_copy   : std_ulogic_vector(wb_out.sel'range) := (others => '1');
    signal adr_copy   : std_ulogic_vector(nested.io.adr'left downto nested.io.adr'right) := (others => '0');
begin
    process
        variable v_sum : integer := 0;
    begin
        wait for 1 ns;

        assert data_copy'left = 31 and data_copy'length = 32
            report "FAILED: wb_out.dat'left signal width" severity failure;
        assert sel_copy'left = 3 and sel_copy'right = 0 and sel_copy'length = 4
            report "FAILED: wb_out.sel'range signal bounds" severity failure;
        assert adr_copy'left = 29 and adr_copy'length = 30
            report "FAILED: nested.io.adr'left signal width" severity failure;

        v_sum := c_io.dat'left + c_io.sel'length + wb_out.adr'high;
        assert v_sum = 31 + 4 + 29
            report "FAILED: record field array attr expression" severity failure;

        report "PASSED: test_record_field_array_attr";
        wait;
    end process;
end architecture sim;
