-- test_entity_generic_type.vhd
-- Tests VHDL-2008 generic types and generic functions in entity declarations.
-- Translated from vhdl_2008/tb_entity_generic_type.vhd

-- Generic types in entity
entity entity_generic_type is
  generic (
    type mytype;
    function is_good (x : mytype) return boolean
  );
  port (
    data : in  mytype;
    good : out boolean
  );
end entity;

architecture arch of entity_generic_type is
begin
  good <= is_good(data);
end architecture arch;

entity test_entity_generic_type is
end entity;

architecture tb of test_entity_generic_type is

  function integer_good (x : integer) return boolean is
  begin
    if x /= 0 then
      return true;
    else
      return false;
    end if;
  end function integer_good;

  signal data : integer;
  signal good : boolean;

begin
  uut : entity work.entity_generic_type
    generic map (
      mytype  => integer,
      is_good => integer_good
    )
    port map (
      data => data,
      good => good
    );

  process is
  begin
    data <= 10;
    wait for 1 ns;
    assert good report "FAILED: is_good(10) should be true" severity failure;

    data <= 0;
    wait for 1 ns;
    assert not good report "FAILED: is_good(0) should be false" severity failure;

    report "PASSED";
    wait;
  end process;

end architecture tb;
