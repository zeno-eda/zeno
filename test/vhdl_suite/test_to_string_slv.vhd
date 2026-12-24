-- Regression test for to_string on std_logic_vector, std_logic, bit_vector,
-- bit, character, boolean, and user-defined enums across VM and C backends.

library ieee;
use ieee.std_logic_1164.all;

entity test_to_string_slv is
end entity;

architecture sim of test_to_string_slv is
    type color_t is (red, green, blue);
begin
    main : process
        variable v8  : std_logic_vector(7 downto 0) := "00001010";
        variable v9  : std_logic_vector(8 downto 0) := "UX01ZWLH-";
        variable bv4 : bit_vector(3 downto 0)       := "1010";
        variable sl  : std_logic                    := 'Z';
        variable b   : bit                          := '1';
        variable ch  : character                    := 'Q';
        variable fl  : boolean                      := true;
        variable col : color_t                      := green;
    begin
        assert to_string(v8) = "00001010"
            report "to_string(v8) got: " & to_string(v8)
            severity failure;
        assert to_string(v9) = "UX01ZWLH-"
            report "to_string(v9) got: " & to_string(v9)
            severity failure;
        assert to_string(bv4) = "1010"
            report "to_string(bv4) got: " & to_string(bv4)
            severity failure;
        assert to_string(sl) = "Z"
            report "to_string(sl) got: " & to_string(sl)
            severity failure;
        assert to_string(b) = "1"
            report "to_string(b) got: " & to_string(b)
            severity failure;
        assert to_string(ch) = "Q"
            report "to_string(ch) got: " & to_string(ch)
            severity failure;
        assert to_string(fl) = "true"
            report "to_string(fl) got: " & to_string(fl)
            severity failure;
        assert to_string(col) = "GREEN"
            report "to_string(col) got: " & to_string(col)
            severity failure;

        report "PASSED: test_to_string_slv";
        std.env.stop(0);
    end process;
end architecture;
