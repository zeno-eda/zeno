-- test_image_value.vhd
-- Verifies 'image (scalar -> string) and 'value (string -> scalar) attributes.
entity test_image_value is
end entity;

architecture sim of test_image_value is
    type color is (RED, GREEN, BLUE);
begin
    process
        variable i   : integer := 42;
        variable f   : real    := 2.5;
        variable c   : color  := GREEN;
        variable img : string(1 to 8);
        variable rv  : real;
        variable iv  : integer;
        variable cv  : color;
    begin
        -- integer'image
        assert integer'image(0)   = "0"   report "FAIL: image(0)"   severity error;
        assert integer'image(42)  = "42"  report "FAIL: image(42)"  severity error;
        assert integer'image(-7)  = "-7"  report "FAIL: image(-7)"  severity error;

        -- integer'value
        iv := integer'value("123");
        assert iv = 123 report "FAIL: value(123)" severity error;

        iv := integer'value("-5");
        assert iv = -5  report "FAIL: value(-5)"  severity error;

        -- enum'image
        assert color'image(RED)   = "RED"   report "FAIL: color image RED"   severity error;
        assert color'image(GREEN) = "GREEN" report "FAIL: color image GREEN" severity error;
        assert color'image(BLUE)  = "BLUE"  report "FAIL: color image BLUE"  severity error;

        -- enum'value
        cv := color'value("BLUE");
        assert cv = BLUE report "FAIL: color value BLUE" severity error;

        cv := color'value("RED");
        assert cv = RED  report "FAIL: color value RED"  severity error;

        report "PASSED: Image and Value attributes";
        wait;
    end process;
end architecture;
