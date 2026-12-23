-- Regression test for per-entity and per-architecture context-clause scoping
-- (use clauses and context references). Mirrors the neorv32_imem_rom vs
-- neorv32_bootrom_rom conflict where multiple packages export the same
-- constant, subtype, and function names, and neither alphabetical order nor
-- last-unit order may decide which one an entity or architecture sees.
package pkg_ctx_a is
    constant IMG_SIZE_C : natural := 4;
    constant IMG_VAL_C  : integer := 111;
    subtype word_t is integer range 0 to 255;
    function magic_fn return integer;
end package pkg_ctx_a;

package body pkg_ctx_a is
    function magic_fn return integer is
    begin
        return 1110;
    end function magic_fn;
end package body pkg_ctx_a;

package pkg_ctx_b is
    constant IMG_SIZE_C : natural := 2;
    constant IMG_VAL_C  : integer := 222;
    subtype word_t is integer range 0 to 15;
    function magic_fn return integer;
end package pkg_ctx_b;

package body pkg_ctx_b is
    function magic_fn return integer is
    begin
        return 2220;
    end function magic_fn;
end package body pkg_ctx_b;

package pkg_ctx_c is
    constant IMG_SIZE_C : natural := 8;
    constant IMG_VAL_C  : integer := 333;
    function magic_fn return integer;
end package pkg_ctx_c;

package body pkg_ctx_c is
    function magic_fn return integer is
    begin
        return 3330;
    end function magic_fn;
end package body pkg_ctx_c;

context ctx_sel_a is
    library work;
    use work.pkg_ctx_a.all;
end context ctx_sel_a;

-- Entity A uses pkg_ctx_a via a context reference (alphabetically first and
-- defined before pkg_ctx_b / pkg_ctx_c so neither fallback nor leakage helps).
context work.ctx_sel_a;
entity ent_use_a is
    port (
        size_o  : out natural;
        val_o   : out integer;
        magic_o : out integer;
        wmax_o  : out integer
    );
end entity ent_use_a;

architecture rtl of ent_use_a is
    constant w_c : word_t := word_t'high;
begin
    size_o  <= IMG_SIZE_C;
    val_o   <= IMG_VAL_C;
    magic_o <= magic_fn;
    wmax_o  <= w_c;
end architecture rtl;

-- Entity B explicitly uses pkg_ctx_b (same identifiers as pkg_ctx_a).
use work.pkg_ctx_b.all;
entity ent_use_b is
    port (
        size_o  : out natural;
        val_o   : out integer;
        magic_o : out integer;
        wmax_o  : out integer
    );
end entity ent_use_b;

architecture rtl of ent_use_b is
    constant w_c : word_t := word_t'high;
begin
    size_o  <= IMG_SIZE_C;
    val_o   <= IMG_VAL_C;
    magic_o <= magic_fn;
    wmax_o  <= w_c;
end architecture rtl;

-- Entity C declares use work.pkg_ctx_b on the entity, then overrides it with
-- use work.pkg_ctx_c on the architecture.
use work.pkg_ctx_b.all;
entity ent_use_arch_override is
    port (
        arch_size_o : out natural;
        arch_val_o  : out integer;
        arch_mag_o  : out integer
    );
end entity ent_use_arch_override;

use work.pkg_ctx_c.all;
architecture rtl of ent_use_arch_override is
begin
    arch_size_o <= IMG_SIZE_C;
    arch_val_o  <= IMG_VAL_C;
    arch_mag_o  <= magic_fn;
end architecture rtl;

-- Top-level explicitly uses pkg_ctx_a and instantiates B and C before checking
-- its own constants and functions to verify child use clauses do not leak back.
use work.pkg_ctx_a.all;
entity test_entity_use_clause_scoping is
end entity test_entity_use_clause_scoping;

architecture sim of test_entity_use_clause_scoping is
    signal a_size, b_size, c_asize : natural := 0;
    signal a_val, b_val, c_val     : integer := 0;
    signal a_mag, b_mag, c_mag     : integer := 0;
    signal a_wmax, b_wmax          : integer := 0;
begin
    u_b : entity work.ent_use_b
        port map (
            size_o  => b_size,
            val_o   => b_val,
            magic_o => b_mag,
            wmax_o  => b_wmax
        );

    u_c : entity work.ent_use_arch_override
        port map (
            arch_size_o => c_asize,
            arch_val_o  => c_val,
            arch_mag_o  => c_mag
        );

    u_a : entity work.ent_use_a
        port map (
            size_o  => a_size,
            val_o   => a_val,
            magic_o => a_mag,
            wmax_o  => a_wmax
        );

    check : process
    begin
        wait for 1 ns;

        assert a_size = 4 and a_val = 111 and a_mag = 1110 and a_wmax = 255
            report "ent_use_a did not see pkg_ctx_a via context ref" severity failure;
        assert b_size = 2 and b_val = 222 and b_mag = 2220 and b_wmax = 15
            report "ent_use_b did not see pkg_ctx_b" severity failure;
        assert c_asize = 8 and c_val = 333 and c_mag = 3330
            report "ent_use_arch_override did not see pkg_ctx_c" severity failure;

        -- Verify child instantiations did not leak pkg_ctx_b or pkg_ctx_c into top-level
        assert IMG_SIZE_C = 4 and IMG_VAL_C = 111 and magic_fn = 1110
            report "child use clause leaked into parent scope" severity failure;

        report "PASSED: test_entity_use_clause_scoping";
        std.env.stop(0);
    end process check;
end architecture sim;
