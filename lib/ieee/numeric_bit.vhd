package numeric_bit is
    type unsigned is array (natural range <>) of bit;
    type signed is array (natural range <>) of bit;
    -- Arithmetic operators
    function "+" (l, r : unsigned) return unsigned;
    function "+" (l, r : signed) return signed;
    function "+" (l : unsigned; r : integer) return unsigned;
    function "+" (l : integer; r : unsigned) return unsigned;
    function "+" (l : signed; r : integer) return signed;
    function "+" (l : integer; r : signed) return signed;
    function "-" (l, r : unsigned) return unsigned;
    function "-" (l, r : signed) return signed;
    function "-" (l : unsigned; r : integer) return unsigned;
    function "-" (l : integer; r : unsigned) return unsigned;
    function "-" (l : signed; r : integer) return signed;
    function "-" (l : integer; r : signed) return signed;
    function "*" (l, r : unsigned) return unsigned;
    function "*" (l, r : signed) return signed;
    function "*" (l : unsigned; r : integer) return unsigned;
    function "*" (l : integer; r : unsigned) return unsigned;
    function "*" (l : signed; r : integer) return signed;
    function "*" (l : integer; r : signed) return signed;
    function "/" (l, r : unsigned) return unsigned;
    function "/" (l, r : signed) return signed;
    function "/" (l : unsigned; r : integer) return unsigned;
    function "/" (l : integer; r : unsigned) return unsigned;
    function "/" (l : signed; r : integer) return signed;
    function "/" (l : integer; r : signed) return signed;
    function "rem" (l, r : unsigned) return unsigned;
    function "rem" (l, r : signed) return signed;
    function "mod" (l, r : unsigned) return unsigned;
    function "mod" (l, r : signed) return signed;
    -- Relational operators
    function ">"  (l, r : unsigned) return boolean;
    function ">"  (l, r : signed) return boolean;
    function "<"  (l, r : unsigned) return boolean;
    function "<"  (l, r : signed) return boolean;
    function "<=" (l, r : unsigned) return boolean;
    function "<=" (l, r : signed) return boolean;
    function ">=" (l, r : unsigned) return boolean;
    function ">=" (l, r : signed) return boolean;
    function "="  (l, r : unsigned) return boolean;
    function "="  (l, r : signed) return boolean;
    function "/=" (l, r : unsigned) return boolean;
    function "/=" (l, r : signed) return boolean;
    -- Logical operators
    function "not"  (l : unsigned) return unsigned;
    function "not"  (l : signed) return signed;
    function "and"  (l, r : unsigned) return unsigned;
    function "and"  (l, r : signed) return signed;
    function "or"   (l, r : unsigned) return unsigned;
    function "or"   (l, r : signed) return signed;
    function "xor"  (l, r : unsigned) return unsigned;
    function "xor"  (l, r : signed) return signed;
    function "nand" (l, r : unsigned) return unsigned;
    function "nand" (l, r : signed) return signed;
    function "nor"  (l, r : unsigned) return unsigned;
    function "nor"  (l, r : signed) return signed;
    function "xnor" (l, r : unsigned) return unsigned;
    function "xnor" (l, r : signed) return signed;
    -- Conversion functions
    function to_integer (u : unsigned) return integer;
    function to_integer (s : signed) return integer;
    function to_unsigned (arg, size : integer) return unsigned;
    function to_signed (arg, size : integer) return signed;
    -- Resize
    function resize (arg : unsigned; new_size : natural) return unsigned;
    function resize (arg : signed; new_size : natural) return signed;
    -- Shift and Rotate
    function shift_left  (arg : unsigned; count : natural) return unsigned;
    function shift_right (arg : unsigned; count : natural) return unsigned;
    function rotate_left (arg : unsigned; count : natural) return unsigned;
    function rotate_right (arg : unsigned; count : natural) return unsigned;
    function shift_left  (arg : signed; count : natural) return signed;
    function shift_right (arg : signed; count : natural) return signed;
    function rotate_left (arg : signed; count : natural) return signed;
    function rotate_right (arg : signed; count : natural) return signed;
end package numeric_bit;
package body numeric_bit is
    function to_integer (u : unsigned) return integer is
        variable result : integer := 0;
        variable bit_val : integer;
    begin
        for i in u'range loop
            if u(i) = '1' then bit_val := 1; else bit_val := 0; end if;
            result := result * 2 + bit_val;
        end loop;
        return result;
    end function;
    function to_integer (s : signed) return integer is
        variable result : integer := 0;
        variable is_neg : boolean := false;
        variable bit_val : integer;
    begin
        if s'length = 0 then return 0; end if;
        if s(s'left) = '1' then
            is_neg := true;
            for i in s'range loop
                if s(i) = '1' then bit_val := 0; else bit_val := 1; end if;
                result := result * 2 + bit_val;
            end loop;
            result := result + 1;
            return -result;
        else
            for i in s'range loop
                if s(i) = '1' then bit_val := 1; else bit_val := 0; end if;
                result := result * 2 + bit_val;
            end loop;
            return result;
        end if;
    end function;
    function to_unsigned (arg, size : integer) return unsigned is
        variable result : unsigned(size-1 downto 0);
        variable temp : integer;
    begin
        temp := arg;
        for i in 0 to size-1 loop
            if (temp rem 2) /= 0 then result(i) := '1'; else result(i) := '0'; end if;
            temp := temp / 2;
        end loop;
        return result;
    end function;
    function to_signed (arg, size : integer) return signed is
        variable result : signed(size-1 downto 0);
        variable temp : integer;
    begin
        if arg < 0 then temp := -(arg + 1); else temp := arg; end if;
        for i in 0 to size-1 loop
            if (temp rem 2) /= 0 then result(i) := '1'; else result(i) := '0'; end if;
            temp := temp / 2;
        end loop;
        if arg < 0 then
            for i in 0 to size-1 loop
                if result(i) = '1' then result(i) := '0'; else result(i) := '1'; end if;
            end loop;
        end if;
        return result;
    end function;
    function "+" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) + to_integer(r), l'length);
    end function;
    function "+" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) + to_integer(r), l'length);
    end function;
    function "+" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) + r, l'length);
    end function;
    function "+" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l + to_integer(r), r'length);
    end function;
    function "+" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) + r, l'length);
    end function;
    function "+" (l : integer; r : signed) return signed is begin
        return to_signed(l + to_integer(r), r'length);
    end function;
    function "-" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) - to_integer(r), l'length);
    end function;
    function "-" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) - to_integer(r), l'length);
    end function;
    function "-" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) - r, l'length);
    end function;
    function "-" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l - to_integer(r), r'length);
    end function;
    function "-" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) - r, l'length);
    end function;
    function "-" (l : integer; r : signed) return signed is begin
        return to_signed(l - to_integer(r), r'length);
    end function;
    function "*" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) * to_integer(r), l'length);
    end function;
    function "*" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) * to_integer(r), l'length);
    end function;
    function "*" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) * r, l'length);
    end function;
    function "*" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l * to_integer(r), r'length);
    end function;
    function "*" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) * r, l'length);
    end function;
    function "*" (l : integer; r : signed) return signed is begin
        return to_signed(l * to_integer(r), r'length);
    end function;
    function "/" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) / to_integer(r), l'length);
    end function;
    function "/" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) / to_integer(r), l'length);
    end function;
    function "/" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) / r, l'length);
    end function;
    function "/" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l / to_integer(r), r'length);
    end function;
    function "/" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) / r, l'length);
    end function;
    function "/" (l : integer; r : signed) return signed is begin
        return to_signed(l / to_integer(r), r'length);
    end function;
    function "rem" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) rem to_integer(r), l'length);
    end function;
    function "rem" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) rem to_integer(r), l'length);
    end function;
    function "rem" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) rem r, l'length);
    end function;
    function "rem" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l rem to_integer(r), r'length);
    end function;
    function "rem" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) rem r, l'length);
    end function;
    function "rem" (l : integer; r : signed) return signed is begin
        return to_signed(l rem to_integer(r), r'length);
    end function;
    function "mod" (l, r : unsigned) return unsigned is begin
        return to_unsigned(to_integer(l) mod to_integer(r), l'length);
    end function;
    function "mod" (l, r : signed) return signed is begin
        return to_signed(to_integer(l) mod to_integer(r), l'length);
    end function;
    function "mod" (l : unsigned; r : integer) return unsigned is begin
        return to_unsigned(to_integer(l) mod r, l'length);
    end function;
    function "mod" (l : integer; r : unsigned) return unsigned is begin
        return to_unsigned(l mod to_integer(r), r'length);
    end function;
    function "mod" (l : signed; r : integer) return signed is begin
        return to_signed(to_integer(l) mod r, l'length);
    end function;
    function "mod" (l : integer; r : signed) return signed is begin
        return to_signed(l mod to_integer(r), r'length);
    end function;
    function ">"  (l, r : unsigned) return boolean is begin return to_integer(l) > to_integer(r); end function;
    function ">"  (l, r : signed) return boolean is begin return to_integer(l) > to_integer(r); end function;
    function "<"  (l, r : unsigned) return boolean is begin return to_integer(l) < to_integer(r); end function;
    function "<"  (l, r : signed) return boolean is begin return to_integer(l) < to_integer(r); end function;
    function ">="  (l, r : unsigned) return boolean is begin return to_integer(l) >= to_integer(r); end function;
    function ">="  (l, r : signed) return boolean is begin return to_integer(l) >= to_integer(r); end function;
    function "<="  (l, r : unsigned) return boolean is begin return to_integer(l) <= to_integer(r); end function;
    function "<="  (l, r : signed) return boolean is begin return to_integer(l) <= to_integer(r); end function;
    function "="  (l, r : unsigned) return boolean is begin return to_integer(l) = to_integer(r); end function;
    function "="  (l, r : signed) return boolean is begin return to_integer(l) = to_integer(r); end function;
    function "/="  (l, r : unsigned) return boolean is begin return to_integer(l) /= to_integer(r); end function;
    function "/="  (l, r : signed) return boolean is begin return to_integer(l) /= to_integer(r); end function;
    function "not"  (l : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop if l(l'low+i)='1' then res(i):='0'; else res(i):='1'; end if; end loop; return res; end function;
    function "not"  (l : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop if l(l'low+i)='1' then res(i):='0'; else res(i):='1'; end if; end loop; return res; end function;
    function "and" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) and r(r'low+i); end loop; return res; end function;
    function "and" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) and r(r'low+i); end loop; return res; end function;
    function "or" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) or r(r'low+i); end loop; return res; end function;
    function "or" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) or r(r'low+i); end loop; return res; end function;
    function "xor" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) xor r(r'low+i); end loop; return res; end function;
    function "xor" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) xor r(r'low+i); end loop; return res; end function;
    function "nand" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) nand r(r'low+i); end loop; return res; end function;
    function "nand" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) nand r(r'low+i); end loop; return res; end function;
    function "nor" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) nor r(r'low+i); end loop; return res; end function;
    function "nor" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) nor r(r'low+i); end loop; return res; end function;
    function "xnor" (l, r : unsigned) return unsigned is variable res : unsigned(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) xnor r(r'low+i); end loop; return res; end function;
    function "xnor" (l, r : signed) return signed is variable res : signed(l'length-1 downto 0); begin for i in 0 to l'length-1 loop res(i) := l(l'low+i) xnor r(r'low+i); end loop; return res; end function;
    function resize (arg : unsigned; new_size : natural) return unsigned is variable res: unsigned(new_size-1 downto 0) := (others => '0'); begin for i in 0 to arg'length-1 loop if i < new_size then res(i) := arg(arg'low+i); end if; end loop; return res; end function;
    function resize (arg : signed; new_size : natural) return signed is variable res: signed(new_size-1 downto 0) := (others => '0'); begin if arg'length > 0 and arg(arg'high) = '1' then res := (others => '1'); end if; for i in 0 to arg'length-1 loop if i < new_size then res(i) := arg(arg'low+i); end if; end loop; return res; end function;
    function shift_left (arg : unsigned; count : natural) return unsigned is variable res: unsigned(arg'length-1 downto 0) := (others => '0'); begin if count < arg'length then for i in 0 to arg'length - 1 - count loop res(i + count) := arg(arg'low + i); end loop; end if; return res; end function;
    function shift_right (arg : unsigned; count : natural) return unsigned is variable res: unsigned(arg'length-1 downto 0) := (others => '0'); begin if count < arg'length then for i in 0 to arg'length - 1 - count loop res(i) := arg(arg'low + i + count); end loop; end if; return res; end function;
    function rotate_left (arg : unsigned; count : natural) return unsigned is variable res: unsigned(arg'length-1 downto 0); variable rot: integer; begin if arg'length = 0 then return arg; end if; rot := count rem arg'length; if rot = 0 then for i in 0 to arg'length - 1 loop res(i) := arg(arg'low + i); end loop; else for i in 0 to arg'length - 1 loop if i < rot then res(i) := arg(arg'low + i + arg'length - rot); else res(i) := arg(arg'low + i - rot); end if; end loop; end if; return res; end function;
    function rotate_right (arg : unsigned; count : natural) return unsigned is variable res: unsigned(arg'length-1 downto 0); variable rot: integer; begin if arg'length = 0 then return arg; end if; rot := count rem arg'length; if rot = 0 then for i in 0 to arg'length - 1 loop res(i) := arg(arg'low + i); end loop; else for i in 0 to arg'length - 1 loop if i < arg'length - rot then res(i) := arg(arg'low + i + rot); else res(i) := arg(arg'low + i - (arg'length - rot)); end if; end loop; end if; return res; end function;
    function shift_left (arg : signed; count : natural) return signed is variable res: signed(arg'length-1 downto 0) := (others => '0'); begin if count < arg'length then for i in 0 to arg'length - 1 - count loop res(i + count) := arg(arg'low + i); end loop; end if; return res; end function;
    function shift_right (arg : signed; count : natural) return signed is variable res: signed(arg'length-1 downto 0); variable sign_bit: bit; begin if arg'length = 0 then return arg; end if; sign_bit := arg(arg'left); res := (others => sign_bit); if count < arg'length then for i in 0 to arg'length - 1 - count loop res(i) := arg(arg'low + i + count); end loop; end if; return res; end function;
    function rotate_left (arg : signed; count : natural) return signed is variable res: signed(arg'length-1 downto 0); variable rot: integer; begin if arg'length = 0 then return arg; end if; rot := count rem arg'length; if rot = 0 then for i in 0 to arg'length - 1 loop res(i) := arg(arg'low + i); end loop; else for i in 0 to arg'length - 1 loop if i < rot then res(i) := arg(arg'low + i + arg'length - rot); else res(i) := arg(arg'low + i - rot); end if; end loop; end if; return res; end function;
    function rotate_right (arg : signed; count : natural) return signed is variable res: signed(arg'length-1 downto 0); variable rot: integer; begin if arg'length = 0 then return arg; end if; rot := count rem arg'length; if rot = 0 then for i in 0 to arg'length - 1 loop res(i) := arg(arg'low + i); end loop; else for i in 0 to arg'length - 1 loop if i < arg'length - rot then res(i) := arg(arg'low + i + rot); else res(i) := arg(arg'low + i - (arg'length - rot)); end if; end loop; end if; return res; end function;
end package body numeric_bit;
