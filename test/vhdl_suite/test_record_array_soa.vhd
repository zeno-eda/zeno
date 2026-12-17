-- test_record_array_soa.vhd
-- Layer B3 end-to-end test: Struct-of-Arrays (SoA) decomposition for fixed 1D
-- arrays of records, covering concurrent element drivers, nested records,
-- dynamic loop indexing, field slice/bit assignments, whole-element &
-- whole-array copies, unconstrained subprogram formals, and entity port maps.

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

package soa_test_pkg is
    type meta_t is record
        tag   : std_ulogic_vector(7 downto 0);
        valid : std_ulogic;
    end record meta_t;

    type bus_req_t is record
        addr : std_ulogic_vector(15 downto 0);
        data : std_ulogic_vector(15 downto 0);
        we   : std_ulogic;
        cnt  : integer;
        meta : meta_t;
    end record bus_req_t;

    type bus_req_arr_t is array (natural range <>) of bus_req_t;
    subtype bus_req_4_t is bus_req_arr_t(0 to 3);

    constant init_meta_c : meta_t := (tag => x"00", valid => '0');
    constant init_req_c  : bus_req_t := (
        addr => x"0000",
        data => x"0000",
        we   => '0',
        cnt  => 0,
        meta => init_meta_c
    );

    function xor_tags(arr : bus_req_arr_t) return std_ulogic_vector;
end package soa_test_pkg;

package body soa_test_pkg is
    function xor_tags(arr : bus_req_arr_t) return std_ulogic_vector is
        variable acc_v : std_ulogic_vector(7 downto 0) := x"00";
    begin
        for i in arr'range loop
            if arr(i).meta.valid = '1' then
                acc_v := acc_v xor arr(i).meta.tag;
            end if;
        end loop;
        return acc_v;
    end function xor_tags;
end package body soa_test_pkg;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use work.soa_test_pkg.all;

entity soa_child is
    port (
        req_i : in  bus_req_4_t;
        rsp_o : out bus_req_4_t
    );
end entity soa_child;

architecture rtl of soa_child is
begin
    process(req_i)
        variable tmp_v : bus_req_t;
    begin
        for i in 0 to 3 loop
            tmp_v := req_i(i);
            tmp_v.data := req_i(i).data xor x"00FF";
            tmp_v.cnt  := req_i(i).cnt + 10;
            rsp_o(i) <= tmp_v;
        end loop;
    end process;
end architecture rtl;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use work.soa_test_pkg.all;

entity test_record_array_soa is
end entity test_record_array_soa;

architecture sim of test_record_array_soa is
    constant num_ports_c : natural := 4;
    type port_arr_t is array (0 to num_ports_c - 1) of bus_req_t;

    signal conc_arr : port_arr_t := (others => init_req_c);
    signal dyn_arr  : bus_req_4_t := (others => init_req_c);
    signal ov_arr   : bus_req_4_t := (others => init_req_c);
    signal child_in : bus_req_4_t := (others => init_req_c);
    signal child_out : bus_req_4_t := (others => init_req_c);
    signal elem_a   : bus_req_t := init_req_c;
    signal elem_b   : bus_req_t := init_req_c;
begin
    -- Entity port map over whole SoA record arrays
    u_child : entity work.soa_child
        port map (
            req_i => child_in,
            rsp_o => child_out
        );

    -- Concurrent distinct-element drivers (matching neorv32_bus style)
    conc_arr(0) <= elem_a;
    conc_arr(1) <= elem_b;
    conc_arr(2).addr <= x"BEEF";
    conc_arr(2).we   <= '1';
    conc_arr(3).meta.tag <= x"5A";
    conc_arr(3).meta.valid <= '1';

    -- Test driver and assertions
    process
        variable var_arr : bus_req_4_t := (others => init_req_c);
        variable xtag    : std_ulogic_vector(7 downto 0);
        variable rec_v   : bus_req_t;
    begin
        elem_a <= (
            addr => x"1234",
            data => x"ABCD",
            we   => '1',
            cnt  => 7,
            meta => (tag => x"11", valid => '1')
        );
        elem_b <= (
            addr => x"5678",
            data => x"EFEF",
            we   => '0',
            cnt  => 9,
            meta => (tag => x"22", valid => '1')
        );

        -- Test dynamic index writes, slice writes, nested record writes on variable + signal
        for i in 0 to 3 loop
            var_arr(i).addr := std_ulogic_vector(to_unsigned(i * 16 + 1, 16));
            var_arr(i).data(7 downto 0) := std_ulogic_vector(to_unsigned(i + 16#A0#, 8));
            var_arr(i).data(15) := '1';
            var_arr(i).meta.tag(3 downto 0) := std_ulogic_vector(to_unsigned(i + 5, 4));
            var_arr(i).meta.valid := '1';
            var_arr(i).cnt := i * 3;
            dyn_arr(i) <= var_arr(i);
        end loop;

        -- Whole-array assign followed by single-field override in the same delta
        ov_arr <= (others => init_req_c);
        ov_arr(2).we <= '1';
        ov_arr(2).meta.valid <= '1';
        ov_arr(2).meta.tag(7 downto 4) <= x"C";

        -- Feed child entity
        child_in(0) <= (addr => x"0001", data => x"1234", we => '1', cnt => 5, meta => (tag => x"0F", valid => '1'));
        child_in(1) <= (addr => x"0002", data => x"A5A5", we => '0', cnt => 6, meta => (tag => x"F0", valid => '1'));
        child_in(2) <= init_req_c;
        child_in(3) <= init_req_c;

        wait for 5 ns;

        -- Concurrent drivers check
        assert conc_arr(0).addr = x"1234" report "FAILED: conc_arr(0).addr" severity failure;
        assert conc_arr(0).meta.tag = x"11" report "FAILED: conc_arr(0).meta.tag" severity failure;
        assert conc_arr(1).data = x"EFEF" report "FAILED: conc_arr(1).data" severity failure;
        assert conc_arr(2).addr = x"BEEF" and conc_arr(2).we = '1' report "FAILED: conc_arr(2)" severity failure;
        assert conc_arr(3).meta.tag = x"5A" and conc_arr(3).meta.valid = '1' report "FAILED: conc_arr(3)" severity failure;

        -- Dynamic array + slice + nested check
        for i in 0 to 3 loop
            rec_v := dyn_arr(i);
            assert rec_v.addr = std_ulogic_vector(to_unsigned(i * 16 + 1, 16))
                report "FAILED: dyn_arr.addr" severity failure;
            assert rec_v.data(7 downto 0) = std_ulogic_vector(to_unsigned(i + 16#A0#, 8))
                report "FAILED: dyn_arr.data slice" severity failure;
            assert rec_v.data(15) = '1' report "FAILED: dyn_arr.data(15)" severity failure;
            assert rec_v.meta.tag(3 downto 0) = std_ulogic_vector(to_unsigned(i + 5, 4))
                report "FAILED: dyn_arr.meta.tag" severity failure;
            assert rec_v.cnt = i * 3 report "FAILED: dyn_arr.cnt" severity failure;
        end loop;

        -- Whole-array + element override check
        assert ov_arr(0).we = '0' and ov_arr(2).we = '1' and ov_arr(2).meta.valid = '1'
            report "FAILED: ov_arr override" severity failure;
        assert ov_arr(2).meta.tag = x"C0"
            report "FAILED: ov_arr slice override" severity failure;

        -- Child entity port map check
        assert child_out(0).data = x"12CB" and child_out(0).cnt = 15
            report "FAILED: child_out(0)" severity failure;
        assert child_out(1).data = x"A55A" and child_out(1).cnt = 16
            report "FAILED: child_out(1)" severity failure;

        -- Unconstrained formal subprogram check: x"0F" xor x"F0" = x"FF"
        xtag := xor_tags(child_in);
        assert xtag = x"FF" report "FAILED: xor_tags unconstrained formal" severity failure;

        report "PASSED: test_record_array_soa";
        wait;
    end process;
end architecture sim;
