use std.textio.all;
package std_logic_1164 is
    type std_ulogic is ('U', 'X', '0', '1', 'Z', 'W', 'L', 'H', '-');
    type std_ulogic_vector is array (natural range <>) of std_ulogic;
    function resolved (s : std_ulogic_vector) return std_ulogic;
    subtype std_logic is resolved std_ulogic;
    type std_logic_vector is array (natural range <>) of std_logic;
    -- Logical operators
    function "and"  (l, r : std_ulogic) return std_ulogic;
    function "nand" (l, r : std_ulogic) return std_ulogic;
    function "or"   (l, r : std_ulogic) return std_ulogic;
    function "nor"  (l, r : std_ulogic) return std_ulogic;
    function "xor"  (l, r : std_ulogic) return std_ulogic;
    function "xnor" (l, r : std_ulogic) return std_ulogic;
    function "not"  (l : std_ulogic) return std_ulogic;
    function "??"   (l : std_ulogic) return boolean;
    -- Conversion functions
    function to_bit (s : std_ulogic; xmap : bit := '0') return bit;
    function to_bitvector (s : std_ulogic_vector; xmap : bit := '0') return bit_vector;
    function to_bitvector (s : std_ulogic; xmap : bit := '0') return bit;
    function to_stdulogic (b : bit) return std_ulogic;
    function to_stdulogicvector (b : bit_vector) return std_ulogic_vector;
    function to_stdulogicvector (s : std_ulogic_vector) return std_ulogic_vector;
    function to_stdlogicvector (b : bit_vector) return std_logic_vector;
    function to_stdlogicvector (s : std_ulogic_vector) return std_logic_vector;
    -- Strength reduction
    function to_x01  (s : std_ulogic) return std_ulogic;
    function to_x01z (s : std_ulogic) return std_ulogic;
    function to_ux01 (s : std_ulogic) return std_ulogic;
    -- Edge detection
    function rising_edge  (signal s : std_ulogic) return boolean;
    function falling_edge (signal s : std_ulogic) return boolean;
    -- Unknown value detection
    function is_x (s : std_ulogic) return boolean;
    function is_x (s : std_ulogic_vector) return boolean;
    function is_x (s : std_logic_vector) return boolean;
    -- VHDL-2008 string formatting
    function to_string  (value : std_ulogic) return string;
    function to_string  (value : std_ulogic_vector) return string;
    function to_string  (value : std_logic_vector) return string;
    function to_bstring (value : std_ulogic_vector) return string;
    function to_bstring (value : std_logic_vector) return string;
    function to_ostring (value : std_ulogic_vector) return string;
    function to_ostring (value : std_logic_vector) return string;
    function to_hstring (value : std_ulogic_vector) return string;
    function to_hstring (value : std_logic_vector) return string;
    -- VHDL-2008 TextIO procedures (LRM 16.7)
    procedure read (l : inout line; value : out std_ulogic; good : out boolean);
    procedure read (l : inout line; value : out std_ulogic);
    procedure read (l : inout line; value : out std_logic_vector; good : out boolean);
    procedure read (l : inout line; value : out std_logic_vector);
    procedure read (l : inout line; value : out std_ulogic_vector; good : out boolean);
    procedure read (l : inout line; value : out std_ulogic_vector);
    procedure write (l : inout line; value : in std_ulogic; justified : in side := right; field : in width := 0);
    procedure write (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0);
    procedure write (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0);
    procedure hread (l : inout line; value : out std_logic_vector; good : out boolean);
    procedure hread (l : inout line; value : out std_logic_vector);
    procedure hread (l : inout line; value : out std_ulogic_vector; good : out boolean);
    procedure hread (l : inout line; value : out std_ulogic_vector);
    procedure hwrite (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0);
    procedure hwrite (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0);
    procedure oread (l : inout line; value : out std_logic_vector; good : out boolean);
    procedure oread (l : inout line; value : out std_logic_vector);
    procedure oread (l : inout line; value : out std_ulogic_vector; good : out boolean);
    procedure oread (l : inout line; value : out std_ulogic_vector);
    procedure owrite (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0);
    procedure owrite (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0);
end package std_logic_1164;
package body std_logic_1164 is
    type stdlogic_1d is array (std_ulogic) of std_ulogic;
    type stdlogic_2d is array (std_ulogic, std_ulogic) of std_ulogic;
    constant resolution_table : stdlogic_2d := (
        ('U', 'U', 'U', 'U', 'U', 'U', 'U', 'U', 'U'), -- | U |
        ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X'), -- | X |
        ('U', 'X', '0', 'X', '0', '0', '0', '0', 'X'), -- | 0 |
        ('U', 'X', 'X', '1', '1', '1', '1', '1', 'X'), -- | 1 |
        ('U', 'X', '0', '1', 'Z', 'W', 'L', 'H', 'X'), -- | Z |
        ('U', 'X', '0', '1', 'W', 'W', 'W', 'W', 'X'), -- | W |
        ('U', 'X', '0', '1', 'L', 'W', 'L', 'W', 'X'), -- | L |
        ('U', 'X', '0', '1', 'H', 'W', 'W', 'H', 'X'), -- | H |
        ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X')  -- | - |
    );
    function resolved (s : std_ulogic_vector) return std_ulogic is
        variable result : std_ulogic := 'Z';
    begin
        if s'length = 1 then
            return s(s'low);
        else
            for i in s'range loop
                result := resolution_table(result, s(i));
            end loop;
        end if;
        return result;
    end function resolved;
    function "and" (l, r : std_ulogic) return std_ulogic is
        constant and_table : stdlogic_2d := (
            ('U', 'U', '0', 'U', 'U', 'U', '0', 'U', 'U'), -- | U |
            ('U', 'X', '0', 'X', 'X', 'X', '0', 'X', 'X'), -- | X |
            ('0', '0', '0', '0', '0', '0', '0', '0', '0'), -- | 0 |
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'), -- | 1 |
            ('U', 'X', '0', 'X', 'X', 'X', '0', 'X', 'X'), -- | Z |
            ('U', 'X', '0', 'X', 'X', 'X', '0', 'X', 'X'), -- | W |
            ('0', '0', '0', '0', '0', '0', '0', '0', '0'), -- | L |
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'), -- | H |
            ('U', 'X', '0', 'X', 'X', 'X', '0', 'X', 'X')  -- | - |
        );
    begin
        return and_table(l, r);
    end function;
    function "or" (l, r : std_ulogic) return std_ulogic is
        constant or_table : stdlogic_2d := (
            ('U', 'U', 'U', '1', 'U', 'U', 'U', '1', 'U'), -- | U |
            ('U', 'X', 'X', '1', 'X', 'X', 'X', '1', 'X'), -- | X |
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'), -- | 0 |
            ('1', '1', '1', '1', '1', '1', '1', '1', '1'), -- | 1 |
            ('U', 'X', 'X', '1', 'X', 'X', 'X', '1', 'X'), -- | Z |
            ('U', 'X', 'X', '1', 'X', 'X', 'X', '1', 'X'), -- | W |
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'), -- | L |
            ('1', '1', '1', '1', '1', '1', '1', '1', '1'), -- | H |
            ('U', 'X', 'X', '1', 'X', 'X', 'X', '1', 'X')  -- | - |
        );
    begin
        return or_table(l, r);
    end function;
    function "not" (l : std_ulogic) return std_ulogic is
        constant not_table : stdlogic_1d := ('U', 'X', '1', '0', 'X', 'X', '1', '0', 'X');
    begin
        return not_table(l);
    end function;
    function "??" (l : std_ulogic) return boolean is
    begin
        return l = '1' or l = 'H';
    end function;
    function "nand" (l, r : std_ulogic) return std_ulogic is
    begin
        return not (l and r);
    end function;
    function "nor" (l, r : std_ulogic) return std_ulogic is
    begin
        return not (l or r);
    end function;
    function "xor" (l, r : std_ulogic) return std_ulogic is
        constant xor_table : stdlogic_2d := (
            ('U', 'U', 'U', 'U', 'U', 'U', 'U', 'U', 'U'),
            ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X'),
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'),
            ('U', 'X', '1', '0', 'X', 'X', '1', '0', 'X'),
            ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X'),
            ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X'),
            ('U', 'X', '0', '1', 'X', 'X', '0', '1', 'X'),
            ('U', 'X', '1', '0', 'X', 'X', '1', '0', 'X'),
            ('U', 'X', 'X', 'X', 'X', 'X', 'X', 'X', 'X')
        );
    begin
        return xor_table(l, r);
    end function;
    function "xnor" (l, r : std_ulogic) return std_ulogic is
    begin
        return not (l xor r);
    end function;
    function to_bit (s : std_ulogic; xmap : bit := '0') return bit is
    begin
        if s = '0' or s = 'L' then return '0';
        elsif s = '1' or s = 'H' then return '1';
        else return xmap; end if;
    end function;
    function to_stdulogic (b : bit) return std_ulogic is
    begin
        if b = '1' then return '1'; else return '0'; end if;
    end function;
    function to_stdulogicvector (b : bit_vector) return std_ulogic_vector is
        variable result : std_ulogic_vector(b'range);
    begin
        for i in b'range loop
            if b(i) = '1' then result(i) := '1'; else result(i) := '0'; end if;
        end loop;
        return result;
    end function;
    function to_stdulogicvector (s : std_ulogic_vector) return std_ulogic_vector is
    begin
        return s;
    end function;
    function to_stdlogicvector (b : bit_vector) return std_logic_vector is
        variable result : std_logic_vector(b'range);
    begin
        for i in b'range loop
            if b(i) = '1' then result(i) := '1'; else result(i) := '0'; end if;
        end loop;
        return result;
    end function;
    function to_stdlogicvector (s : std_ulogic_vector) return std_logic_vector is
        variable result : std_logic_vector(s'range);
    begin
        for i in s'range loop
            result(i) := s(i);
        end loop;
        return result;
    end function;
    function to_bitvector (s : std_ulogic_vector; xmap : bit := '0') return bit_vector is
        variable result : bit_vector(s'range);
    begin
        for i in s'range loop
            if s(i) = '0' or s(i) = 'L' then result(i) := '0';
            elsif s(i) = '1' or s(i) = 'H' then result(i) := '1';
            else result(i) := xmap; end if;
        end loop;
        return result;
    end function;
    function to_bitvector (s : std_ulogic; xmap : bit := '0') return bit is
    begin
        return to_bit(s, xmap);
    end function;
    function to_x01 (s : std_ulogic) return std_ulogic is
    begin
        if s = '0' or s = 'L' then return '0';
        elsif s = '1' or s = 'H' then return '1';
        else return 'X'; end if;
    end function;
    function to_x01z (s : std_ulogic) return std_ulogic is
    begin
        if s = '0' or s = 'L' then return '0';
        elsif s = '1' or s = 'H' then return '1';
        elsif s = 'Z' then return 'Z';
        else return 'X'; end if;
    end function;
    function to_ux01 (s : std_ulogic) return std_ulogic is
    begin
        if s = 'U' then return 'U';
        elsif s = '0' or s = 'L' then return '0';
        elsif s = '1' or s = 'H' then return '1';
        else return 'X'; end if;
    end function;
    function rising_edge (signal s : std_ulogic) return boolean is
    begin
        return s'event and s = '1' and s'last_value = '0';
    end function;
    function falling_edge (signal s : std_ulogic) return boolean is
    begin
        return s'event and s = '0' and s'last_value = '1';
    end function;
    function is_x (s : std_ulogic) return boolean is
    begin
        return not (s = '0' or s = '1' or s = 'L' or s = 'H');
    end function;
    function is_x (s : std_ulogic_vector) return boolean is
    begin
        for i in s'range loop
            if is_x(s(i)) then
                return true;
            end if;
        end loop;
        return false;
    end function;
    function is_x (s : std_logic_vector) return boolean is
    begin
        return is_x(std_ulogic_vector(s));
    end function;
    function to_string (value : std_ulogic) return string is
    begin
        case value is
            when 'U' => return "U";
            when 'X' => return "X";
            when '0' => return "0";
            when '1' => return "1";
            when 'Z' => return "Z";
            when 'W' => return "W";
            when 'L' => return "L";
            when 'H' => return "H";
            when '-' => return "-";
        end case;
    end function;
    function to_string (value : std_ulogic_vector) return string is
        constant n : integer := value'length;
        variable norm : std_ulogic_vector(n - 1 downto 0);
        variable res : string(1 to n);
        constant logic_chars : string(1 to 9) := "UX01ZWLH-";
    begin
        if n = 0 then
            return "";
        end if;
        norm := value;
        for i in 0 to n - 1 loop
            res(i + 1) := logic_chars(std_ulogic'pos(norm(n - 1 - i)) + 1);
        end loop;
        return res;
    end function;
    function to_string (value : std_logic_vector) return string is
    begin
        return to_string(std_ulogic_vector(value));
    end function;
    function to_bstring (value : std_ulogic_vector) return string is
    begin
        return to_string(value);
    end function;
    function to_bstring (value : std_logic_vector) return string is
    begin
        return to_string(std_ulogic_vector(value));
    end function;
    function to_ostring (value : std_ulogic_vector) return string is
        constant ne : integer := (value'length + 2) / 3;
        variable pad : std_ulogic_vector(ne * 3 - 1 downto 0) := (others => '0');
        variable res : string(1 to ne);
        variable grp : std_ulogic_vector(2 downto 0);
        variable acc : integer;
        variable ok  : boolean;
        constant oct_chars : string(1 to 8) := "01234567";
    begin
        if value'length = 0 then
            return "";
        end if;
        pad(value'length - 1 downto 0) := value;
        for i in 0 to ne - 1 loop
            grp := pad((ne - i) * 3 - 1 downto (ne - i - 1) * 3);
            acc := 0;
            ok := true;
            for j in 2 downto 0 loop
                acc := acc * 2;
                if grp(j) = '1' or grp(j) = 'H' then
                    acc := acc + 1;
                elsif grp(j) /= '0' and grp(j) /= 'L' then
                    ok := false;
                end if;
            end loop;
            if ok then
                res(i + 1) := oct_chars(acc + 1);
            else
                res(i + 1) := 'X';
            end if;
        end loop;
        return res;
    end function;
    function to_ostring (value : std_logic_vector) return string is
    begin
        return to_ostring(std_ulogic_vector(value));
    end function;
    function to_hstring (value : std_ulogic_vector) return string is
        constant ne : integer := (value'length + 3) / 4;
        variable pad : std_ulogic_vector(ne * 4 - 1 downto 0) := (others => '0');
        variable res : string(1 to ne);
        variable nib : std_ulogic_vector(3 downto 0);
        variable acc : integer;
        variable ok  : boolean;
        constant hex_chars : string(1 to 16) := "0123456789ABCDEF";
    begin
        if value'length = 0 then
            return "";
        end if;
        pad(value'length - 1 downto 0) := value;
        for i in 0 to ne - 1 loop
            nib := pad((ne - i) * 4 - 1 downto (ne - i - 1) * 4);
            acc := 0;
            ok := true;
            for j in 3 downto 0 loop
                acc := acc * 2;
                if nib(j) = '1' or nib(j) = 'H' then
                    acc := acc + 1;
                elsif nib(j) /= '0' and nib(j) /= 'L' then
                    ok := false;
                end if;
            end loop;
            if ok then
                res(i + 1) := hex_chars(acc + 1);
            else
                res(i + 1) := 'X';
            end if;
        end loop;
        return res;
    end function;
    function to_hstring (value : std_logic_vector) return string is
    begin
        return to_hstring(std_ulogic_vector(value));
    end function;
    procedure read (l : inout line; value : out std_ulogic; good : out boolean) is begin good := true; end procedure;
    procedure read (l : inout line; value : out std_ulogic) is begin end procedure;
    procedure read (l : inout line; value : out std_logic_vector; good : out boolean) is begin good := true; end procedure;
    procedure read (l : inout line; value : out std_logic_vector) is begin end procedure;
    procedure read (l : inout line; value : out std_ulogic_vector; good : out boolean) is begin good := true; end procedure;
    procedure read (l : inout line; value : out std_ulogic_vector) is begin end procedure;
    procedure write (l : inout line; value : in std_ulogic; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure write (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure write (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure hread (l : inout line; value : out std_logic_vector; good : out boolean) is begin good := true; end procedure;
    procedure hread (l : inout line; value : out std_logic_vector) is begin end procedure;
    procedure hread (l : inout line; value : out std_ulogic_vector; good : out boolean) is begin good := true; end procedure;
    procedure hread (l : inout line; value : out std_ulogic_vector) is begin end procedure;
    procedure hwrite (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure hwrite (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure oread (l : inout line; value : out std_logic_vector; good : out boolean) is begin good := true; end procedure;
    procedure oread (l : inout line; value : out std_logic_vector) is begin end procedure;
    procedure oread (l : inout line; value : out std_ulogic_vector; good : out boolean) is begin good := true; end procedure;
    procedure oread (l : inout line; value : out std_ulogic_vector) is begin end procedure;
    procedure owrite (l : inout line; value : in std_logic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
    procedure owrite (l : inout line; value : in std_ulogic_vector; justified : in side := right; field : in width := 0) is begin end procedure;
end package body std_logic_1164;
