library ieee;
use ieee.std_logic_1164.all;
package std_logic_arith is
    type unsigned is array (natural range <>) of std_logic;
    type signed is array (natural range <>) of std_logic;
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
end package std_logic_arith;
package body std_logic_arith is
    function to_integer (u : unsigned) return integer is
        variable result : integer := 0;
        variable bit_val : integer;
    begin
        for i in u'range loop
            if u(i) = '1' or u(i) = 'H' then bit_val := 1; else bit_val := 0; end if;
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
        if s(s'left) = '1' or s(s'left) = 'H' then
            is_neg := true;
            for i in s'range loop
                if s(i) = '1' or s(i) = 'H' then bit_val := 0; else bit_val := 1; end if;
                result := result * 2 + bit_val;
            end loop;
            result := result + 1;
            return -result;
        else
            for i in s'range loop
                if s(i) = '1' or s(i) = 'H' then bit_val := 1; else bit_val := 0; end if;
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
end package body std_logic_arith;
