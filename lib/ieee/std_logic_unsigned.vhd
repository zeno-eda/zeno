library ieee;
use ieee.std_logic_1164.all;
package std_logic_unsigned is
    function "+" (l, r : std_logic_vector) return std_logic_vector;
    function "+" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "+" (l : integer; r : std_logic_vector) return std_logic_vector;
    function "-" (l, r : std_logic_vector) return std_logic_vector;
    function "-" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "-" (l : integer; r : std_logic_vector) return std_logic_vector;
    function "*" (l, r : std_logic_vector) return std_logic_vector;
    function "*" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "*" (l : integer; r : std_logic_vector) return std_logic_vector;
end package std_logic_unsigned;
package body std_logic_unsigned is
    function to_integer (u : std_logic_vector) return integer is
        variable result : integer := 0;
        variable bit_val : integer;
    begin
        for i in u'range loop
            if u(i) = '1' or u(i) = 'H' then bit_val := 1; else bit_val := 0; end if;
            result := result * 2 + bit_val;
        end loop;
        return result;
    end function;
    function to_vector (arg, size : integer) return std_logic_vector is
        variable result : std_logic_vector(size-1 downto 0);
        variable temp : integer;
    begin
        temp := arg;
        for i in 0 to size-1 loop
            if (temp rem 2) /= 0 then result(i) := '1'; else result(i) := '0'; end if;
            temp := temp / 2;
        end loop;
        return result;
    end function;
    function "+" (l, r : std_logic_vector) return std_logic_vector is begin
        return to_vector(to_integer(l) + to_integer(r), l'length);
    end function;
    function "+" (l : std_logic_vector; r : integer) return std_logic_vector is begin
        return to_vector(to_integer(l) + r, l'length);
    end function;
    function "+" (l : integer; r : std_logic_vector) return std_logic_vector is begin
        return to_vector(l + to_integer(r), r'length);
    end function;
    function "-" (l, r : std_logic_vector) return std_logic_vector is begin
        return to_vector(to_integer(l) - to_integer(r), l'length);
    end function;
    function "-" (l : std_logic_vector; r : integer) return std_logic_vector is begin
        return to_vector(to_integer(l) - r, l'length);
    end function;
    function "-" (l : integer; r : std_logic_vector) return std_logic_vector is begin
        return to_vector(l - to_integer(r), r'length);
    end function;
    function "*" (l, r : std_logic_vector) return std_logic_vector is begin
        return to_vector(to_integer(l) * to_integer(r), l'length);
    end function;
    function "*" (l : std_logic_vector; r : integer) return std_logic_vector is begin
        return to_vector(to_integer(l) * r, l'length);
    end function;
    function "*" (l : integer; r : std_logic_vector) return std_logic_vector is begin
        return to_vector(l * to_integer(r), r'length);
    end function;
end package body std_logic_unsigned;
