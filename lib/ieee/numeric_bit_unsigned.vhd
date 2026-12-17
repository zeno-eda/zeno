package numeric_bit_unsigned is
    function "+" (l, r : bit_vector) return bit_vector;
    function "+" (l : bit_vector; r : integer) return bit_vector;
    function "+" (l : integer; r : bit_vector) return bit_vector;
    function "-" (l, r : bit_vector) return bit_vector;
    function "-" (l : bit_vector; r : integer) return bit_vector;
    function "-" (l : integer; r : bit_vector) return bit_vector;
    function "*" (l, r : bit_vector) return bit_vector;
    function "*" (l : bit_vector; r : integer) return bit_vector;
    function "*" (l : integer; r : bit_vector) return bit_vector;
    function "/" (l, r : bit_vector) return bit_vector;
    function "/" (l : bit_vector; r : integer) return bit_vector;
    function "/" (l : integer; r : bit_vector) return bit_vector;
    function ">"  (l, r : bit_vector) return boolean;
    function "<"  (l, r : bit_vector) return boolean;
    function "<=" (l, r : bit_vector) return boolean;
    function ">=" (l, r : bit_vector) return boolean;
    function "="  (l, r : bit_vector) return boolean;
    function "/=" (l, r : bit_vector) return boolean;
    function to_integer (arg : bit_vector) return integer;
    function to_unsigned (arg, size : integer) return bit_vector;
end package numeric_bit_unsigned;
package body numeric_bit_unsigned is
    function to_integer (arg : bit_vector) return integer is
        variable result : integer := 0;
        variable bit_val : integer;
    begin
        for i in arg'range loop
            if arg(i) = '1' then bit_val := 1; else bit_val := 0; end if;
            result := result * 2 + bit_val;
        end loop;
        return result;
    end function;
    function to_unsigned (arg, size : integer) return bit_vector is
        variable result : bit_vector(size-1 downto 0);
        variable temp : integer;
    begin
        temp := arg;
        for i in 0 to size-1 loop
            if (temp rem 2) /= 0 then result(i) := '1'; else result(i) := '0'; end if;
            temp := temp / 2;
        end loop;
        return result;
    end function;
    function "+" (l, r : bit_vector) return bit_vector is begin
        return to_unsigned(to_integer(l) + to_integer(r), l'length);
    end function;
    function "+" (l : bit_vector; r : integer) return bit_vector is begin
        return to_unsigned(to_integer(l) + r, l'length);
    end function;
    function "+" (l : integer; r : bit_vector) return bit_vector is begin
        return to_unsigned(l + to_integer(r), r'length);
    end function;
    function "-" (l, r : bit_vector) return bit_vector is begin
        return to_unsigned(to_integer(l) - to_integer(r), l'length);
    end function;
    function "-" (l : bit_vector; r : integer) return bit_vector is begin
        return to_unsigned(to_integer(l) - r, l'length);
    end function;
    function "-" (l : integer; r : bit_vector) return bit_vector is begin
        return to_unsigned(l - to_integer(r), r'length);
    end function;
    function "*" (l, r : bit_vector) return bit_vector is begin
        return to_unsigned(to_integer(l) * to_integer(r), l'length + r'length);
    end function;
    function "*" (l : bit_vector; r : integer) return bit_vector is begin
        return to_unsigned(to_integer(l) * r, l'length);
    end function;
    function "*" (l : integer; r : bit_vector) return bit_vector is begin
        return to_unsigned(l * to_integer(r), r'length);
    end function;
    function "/" (l, r : bit_vector) return bit_vector is begin
        return to_unsigned(to_integer(l) / to_integer(r), l'length);
    end function;
    function "/" (l : bit_vector; r : integer) return bit_vector is begin
        return to_unsigned(to_integer(l) / r, l'length);
    end function;
    function "/" (l : integer; r : bit_vector) return bit_vector is begin
        return to_unsigned(l / to_integer(r), r'length);
    end function;
    function ">" (l, r : bit_vector) return boolean is begin
        return to_integer(l) > to_integer(r);
    end function;
    function "<" (l, r : bit_vector) return boolean is begin
        return to_integer(l) < to_integer(r);
    end function;
    function "<=" (l, r : bit_vector) return boolean is begin
        return to_integer(l) <= to_integer(r);
    end function;
    function ">=" (l, r : bit_vector) return boolean is begin
        return to_integer(l) >= to_integer(r);
    end function;
    function "=" (l, r : bit_vector) return boolean is begin
        return to_integer(l) = to_integer(r);
    end function;
    function "/=" (l, r : bit_vector) return boolean is begin
        return to_integer(l) /= to_integer(r);
    end function;
end package body numeric_bit_unsigned;
