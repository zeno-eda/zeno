-- test_enum_literal_overloading.vhd
-- Verifies context-sensitive resolution of overloaded enumeration literals across
-- record aggregates, assignments, relational comparisons, case statements,
-- qualified expressions, and static evaluation.

entity test_enum_literal_overloading is
end entity test_enum_literal_overloading;

architecture sim of test_enum_literal_overloading is
    type facility_t is (NONE, FPU);
    type repeat_t is (DUPD, NONE, DRSP);

    type decode_rom_t is record
        facility : facility_t;
        repeat   : repeat_t;
    end record;

    type wb_state_t is (BUSY, IDLE, WAIT_ACK);
    type rx_state_t is (IDLE, RECV, DONE);

    constant c_rom_init : decode_rom_t := (facility => NONE, repeat => NONE);

    function check_static(f : facility_t; r : repeat_t) return integer is
        variable acc : integer := 0;
    begin
        if f = NONE then
            acc := acc + 10;
        end if;
        if NONE = r then
            acc := acc + 20;
        end if;
        case r is
            when DUPD => acc := acc + 1;
            when NONE => acc := acc + 2;
            when DRSP => acc := acc + 3;
        end case;
        return acc;
    end function;

    constant c_static_score : integer := check_static(facility_t'(NONE), repeat_t'(NONE));

    signal wb_state : wb_state_t := BUSY;
    signal rx_state : rx_state_t := RECV;
begin
    process
        variable ok_cnt : integer := 0;
    begin
        wait for 1 ns;

        assert c_rom_init.facility = NONE
            report "FAILED: c_rom_init.facility /= NONE" severity failure;
        assert c_rom_init.repeat = NONE
            report "FAILED: c_rom_init.repeat /= NONE" severity failure;
        assert facility_t'pos(c_rom_init.facility) = 0
            report "FAILED: facility_t NONE index should be 0" severity failure;
        assert repeat_t'pos(c_rom_init.repeat) = 1
            report "FAILED: repeat_t NONE index should be 1" severity failure;
        assert c_static_score = 32
            report "FAILED: static enum overload score mismatch" severity failure;

        wb_state <= IDLE;
        rx_state <= IDLE;
        wait for 1 ns;

        assert wb_state_t'pos(wb_state) = 1
            report "FAILED: wb_state IDLE index should be 1" severity failure;
        assert rx_state_t'pos(rx_state) = 0
            report "FAILED: rx_state IDLE index should be 0" severity failure;

        if wb_state = IDLE then
            ok_cnt := ok_cnt + 1;
        end if;
        if IDLE = rx_state then
            ok_cnt := ok_cnt + 1;
        end if;

        case wb_state is
            when BUSY     => ok_cnt := ok_cnt + 100;
            when IDLE     => ok_cnt := ok_cnt + 10;
            when WAIT_ACK => ok_cnt := ok_cnt + 200;
        end case;

        case rx_state is
            when IDLE => ok_cnt := ok_cnt + 20;
            when RECV => ok_cnt := ok_cnt + 300;
            when DONE => ok_cnt := ok_cnt + 400;
        end case;

        assert ok_cnt = 32
            report "FAILED: runtime enum overload checks mismatch" severity failure;

        report "PASSED: test_enum_literal_overloading";
        wait;
    end process;
end architecture sim;
