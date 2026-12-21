library ieee;
use ieee.std_logic_1164.all;

-- Regression test for runtime direction handling when indexing unconstrained
-- access-to-array types (e.g. access std_logic_vector allocated ascending vs
-- descending, and access-to-record-array field updates).
entity test_access_slv_direction is
end entity test_access_slv_direction;

architecture sim of test_access_slv_direction is
    type slv_ptr_t is access std_logic_vector;

    type item_t is record
        val : integer;
    end record item_t;
    type item_arr_t is array (natural range <>) of item_t;
    type item_arr_ptr_t is access item_arr_t;

    procedure set_rev_slice (
        p : inout slv_ptr_t;
        s : natural;
        e : natural;
        v : std_logic_vector
    ) is
        alias rv : std_logic_vector(e downto s) is v;
    begin
        for i in s to e loop
            p(i) := rv(i);
        end loop;
    end procedure set_rev_slice;

    impure function get_rev_slice (
        p : slv_ptr_t;
        s : natural;
        e : natural
    ) return std_logic_vector is
        variable res : std_logic_vector(e downto s);
    begin
        for i in s to e loop
            res(i) := p(i);
        end loop;
        return res;
    end function get_rev_slice;
begin
    main : process
        variable p_asc  : slv_ptr_t;
        variable p_desc : slv_ptr_t;
        variable r_asc  : std_logic_vector(3 downto 0);
        variable r_desc : std_logic_vector(3 downto 0);
        variable items  : item_arr_ptr_t;
    begin
        -- Ascending allocation (0 to 3): matches DynamicVectorPkg_slv pattern
        p_asc := new std_logic_vector(0 to 3);
        p_asc(0) := '1';
        set_rev_slice(p_asc, 1, 3, std_logic_vector'("010"));
        assert p_asc(0) = '1' and p_asc(1) = '0' and p_asc(2) = '1' and p_asc(3) = '0'
            report "ascending access slv element mismatch" severity failure;
        r_asc := get_rev_slice(p_asc, 0, 3);
        assert r_asc = "0101"
            report "ascending access slv slice mismatch" severity failure;

        -- Descending allocation (3 downto 0)
        p_desc := new std_logic_vector(3 downto 0);
        p_desc(0) := '1';
        set_rev_slice(p_desc, 1, 3, std_logic_vector'("010"));
        assert p_desc(0) = '1' and p_desc(1) = '0' and p_desc(2) = '1' and p_desc(3) = '0'
            report "descending access slv element mismatch" severity failure;
        r_desc := get_rev_slice(p_desc, 0, 3);
        assert r_desc = "0101"
            report "descending access slv slice mismatch" severity failure;

        -- Ascending access-to-record-array field update
        items := new item_arr_t(0 to 2);
        items(0).val := 11;
        items(1).val := 22;
        items(2).val := 33;
        assert items(0).val = 11 and items(1).val = 22 and items(2).val = 33
            report "ascending access record array field mismatch" severity failure;

        report "PASSED: test_access_slv_direction";
        std.env.stop(0);
    end process main;
end architecture sim;
