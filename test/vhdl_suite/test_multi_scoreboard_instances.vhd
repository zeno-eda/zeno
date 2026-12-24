library ieee;
use ieee.std_logic_1164.all;

-- Regression test for multi-instance protected types calling sibling
-- subprograms with identical profiles (e.g. OSVVM ScoreboardPkg_*).
package multi_sb_gen_pkg is
    generic (
        type item_t;
        constant INIT_ITEM : item_t
    );
    type sb_ptype is protected
        procedure push(x : item_t);
        impure function pop return item_t;
    end protected sb_ptype;
end package multi_sb_gen_pkg;

package body multi_sb_gen_pkg is
    type sb_ptype is protected body
        variable stored : item_t := INIT_ITEM;
        variable valid  : boolean := false;

        impure function is_valid return boolean is
        begin
            return valid;
        end function is_valid;

        procedure local_pop(found : out boolean) is
        begin
            found := is_valid;
            valid := false;
        end procedure local_pop;

        procedure push(x : item_t) is
        begin
            stored := x;
            valid  := true;
        end procedure push;

        impure function pop return item_t is
            variable ok : boolean := false;
        begin
            local_pop(ok);
            assert ok report "scoreboard empty during pop" severity failure;
            return stored;
        end function pop;
    end protected body sb_ptype;
end package body multi_sb_gen_pkg;

library ieee;
use ieee.std_logic_1164.all;

package multi_sb_int_pkg is new work.multi_sb_gen_pkg
    generic map (
        item_t    => integer,
        INIT_ITEM => 0
    );

library ieee;
use ieee.std_logic_1164.all;

package multi_sb_slv_pkg is new work.multi_sb_gen_pkg
    generic map (
        item_t    => std_logic_vector(7 downto 0),
        INIT_ITEM => x"00"
    );

library ieee;
use ieee.std_logic_1164.all;

entity test_multi_scoreboard_instances is
end entity test_multi_scoreboard_instances;

architecture sim of test_multi_scoreboard_instances is
    shared variable sb_i1 : work.multi_sb_int_pkg.sb_ptype;
    shared variable sb_i2 : work.multi_sb_int_pkg.sb_ptype;
    shared variable sb_s1 : work.multi_sb_slv_pkg.sb_ptype;
begin
    main : process
        variable v1 : integer;
        variable v2 : integer;
        variable s1 : std_logic_vector(7 downto 0);
    begin
        sb_i1.push(11);
        sb_i2.push(22);
        sb_s1.push(x"A5");

        v1 := sb_i1.pop;
        v2 := sb_i2.pop;
        s1 := sb_s1.pop;

        assert v1 = 11 report "sb_i1 mismatch" severity failure;
        assert v2 = 22 report "sb_i2 mismatch" severity failure;
        assert s1 = x"A5" report "sb_s1 mismatch" severity failure;

        report "PASSED: test_multi_scoreboard_instances";
        std.env.stop(0);
    end process main;
end architecture sim;
