library ieee;
use ieee.std_logic_1164.all;

-- Regression test for VHDL-2019 generic array type declarations with
-- overloaded subprograms on ElementType vs VectorType (as used in
-- OSVVM DynamicVectorGenericPkg):
--   1. parseITypeDecl preserves array/access type definitions on ITypeDecl.
--   2. walkInterfaceDecl resolves generic array types to VArray so VectorType
--      and ElementType (VectorType'element) have distinct profiles.
package generic_array_ovl_pkg is
    generic (
        type VectorType is array (type is range <>) of type is private
    );

    subtype ElementType is VectorType'element;
    subtype IndexType   is VectorType'index;
    type InternalVectorType is array (natural range <>) of ElementType;

    function count_items (v : ElementType) return integer;
    function count_items (v : VectorType)  return integer;

    procedure tag_value (v : in ElementType; res : out integer);
    procedure tag_value (v : in VectorType;  res : out integer);
end package generic_array_ovl_pkg;

package body generic_array_ovl_pkg is
    function count_items (v : ElementType) return integer is
    begin
        return 1;
    end function count_items;

    function count_items (v : VectorType) return integer is
    begin
        return v'length;
    end function count_items;

    procedure tag_value (v : in ElementType; res : out integer) is
    begin
        res := 10;
    end procedure tag_value;

    procedure tag_value (v : in VectorType; res : out integer) is
    begin
        res := 20 + v'length;
    end procedure tag_value;
end package body generic_array_ovl_pkg;

library ieee;
use ieee.std_logic_1164.all;

package ga_intv_pkg is new work.generic_array_ovl_pkg
    generic map (VectorType => integer_vector);

library ieee;
use ieee.std_logic_1164.all;

package ga_slv_pkg is new work.generic_array_ovl_pkg
    generic map (VectorType => std_logic_vector);

library ieee;
use ieee.std_logic_1164.all;

entity test_generic_array_overload is
end entity test_generic_array_overload;

architecture sim of test_generic_array_overload is
begin
    main : process
        variable t_elem : integer := 0;
        variable t_vec  : integer := 0;
        variable iv     : integer_vector(0 to 2) := (1, 2, 3);
        variable sv     : std_logic_vector(3 downto 0) := "1010";
    begin
        assert work.ga_slv_pkg.count_items(std_logic'('1')) = 1
            report "slv element count mismatch" severity failure;
        assert work.ga_slv_pkg.count_items(sv) = 4
            report "slv vector count mismatch" severity failure;

        work.ga_slv_pkg.tag_value(std_logic'('0'), t_elem);
        work.ga_slv_pkg.tag_value(sv, t_vec);
        assert t_elem = 10 and t_vec = 24
            report "slv tag mismatch" severity failure;

        assert work.ga_intv_pkg.count_items(7) = 1
            report "intv element count mismatch" severity failure;
        assert work.ga_intv_pkg.count_items(iv) = 3
            report "intv vector count mismatch" severity failure;

        work.ga_intv_pkg.tag_value(7, t_elem);
        work.ga_intv_pkg.tag_value(iv, t_vec);
        assert t_elem = 10 and t_vec = 23
            report "intv tag mismatch" severity failure;

        report "PASSED: test_generic_array_overload";
        std.env.stop(0);
    end process main;
end architecture sim;
