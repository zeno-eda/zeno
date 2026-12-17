library ieee;
use ieee.std_logic_1164.all;
package numeric_std_unsigned is
    function "+" (l, r : std_ulogic_vector) return std_ulogic_vector;
    function "+" (l : std_ulogic_vector; r : integer) return std_ulogic_vector;
    function "+" (l : integer; r : std_ulogic_vector) return std_ulogic_vector;
    function "-" (l, r : std_ulogic_vector) return std_ulogic_vector;
    function "-" (l : std_ulogic_vector; r : integer) return std_ulogic_vector;
    function "-" (l : integer; r : std_ulogic_vector) return std_ulogic_vector;
    function "*" (l, r : std_ulogic_vector) return std_ulogic_vector;
    function "*" (l : std_ulogic_vector; r : integer) return std_ulogic_vector;
    function "*" (l : integer; r : std_ulogic_vector) return std_ulogic_vector;
    function "/" (l, r : std_ulogic_vector) return std_ulogic_vector;
    function "/" (l : std_ulogic_vector; r : integer) return std_ulogic_vector;
    function "/" (l : integer; r : std_ulogic_vector) return std_ulogic_vector;
    function ">"  (l, r : std_ulogic_vector) return boolean;
    function "<"  (l, r : std_ulogic_vector) return boolean;
    function "<=" (l, r : std_ulogic_vector) return boolean;
    function ">=" (l, r : std_ulogic_vector) return boolean;
    function "="  (l, r : std_ulogic_vector) return boolean;
    function "/=" (l, r : std_ulogic_vector) return boolean;
    function to_integer (arg : std_ulogic_vector) return integer;
    function to_unsigned (arg, size : integer) return std_ulogic_vector;
end package numeric_std_unsigned;
package body numeric_std_unsigned is
    function to_integer (arg : std_ulogic_vector) return integer is
        variable result : integer := 0;
        variable bit_val : integer;
    begin
        for i in arg'range loop
            if arg(i) = '1' or arg(i) = 'H' then bit_val := 1; else bit_val := 0; end if;
            result := result * 2 + bit_val;
        end loop;
        return result;
    end function;
    function to_unsigned (arg, size : integer) return std_ulogic_vector is
        variable result : std_ulogic_vector(size-1 downto 0);
        variable temp : integer;
    begin
        temp := arg;
        for i in 0 to size-1 loop
            if (temp rem 2) /= 0 then result(i) := '1'; else result(i) := '0'; end if;
            temp := temp / 2;
        end loop;
        return result;
    end function;
    function "+" (l, r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) + to_integer(r), l'length);
    end function;
    function "+" (l : std_ulogic_vector; r : integer) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) + r, l'length);
    end function;
    function "+" (l : integer; r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(l + to_integer(r), r'length);
    end function;
    function "-" (l, r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) - to_integer(r), l'length);
    end function;
    function "-" (l : std_ulogic_vector; r : integer) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) - r, l'length);
    end function;
    function "-" (l : integer; r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(l - to_integer(r), r'length);
    end function;
    function "*" (l, r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) * to_integer(r), l'length + r'length);
    end function;
    function "*" (l : std_ulogic_vector; r : integer) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) * r, l'length);
    end function;
    function "*" (l : integer; r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(l * to_integer(r), r'length);
    end function;
    function "/" (l, r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) / to_integer(r), l'length);
    end function;
    function "/" (l : std_ulogic_vector; r : integer) return std_ulogic_vector is begin
        return to_unsigned(to_integer(l) / r, l'length);
    end function;
    function "/" (l : integer; r : std_ulogic_vector) return std_ulogic_vector is begin
        return to_unsigned(l / to_integer(r), r'length);
    end function;
    function ">" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) > to_integer(r);
    end function;
    function "<" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) < to_integer(r);
    end function;
    function "<=" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) <= to_integer(r);
    end function;
    function ">=" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) >= to_integer(r);
    end function;
    function "=" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) = to_integer(r);
    end function;
    function "/=" (l, r : std_ulogic_vector) return boolean is begin
        return to_integer(l) /= to_integer(r);
    end function;
end package body numeric_std_unsigned;
