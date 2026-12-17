library ieee;
use ieee.std_logic_1164.all;
package std_logic_signed is
    function "+" (l, r : std_logic_vector) return std_logic_vector;
    function "+" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "+" (l : integer; r : std_logic_vector) return std_logic_vector;
    function "-" (l, r : std_logic_vector) return std_logic_vector;
    function "-" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "-" (l : integer; r : std_logic_vector) return std_logic_vector;
    function "*" (l, r : std_logic_vector) return std_logic_vector;
    function "*" (l : std_logic_vector; r : integer) return std_logic_vector;
    function "*" (l : integer; r : std_logic_vector) return std_logic_vector;
end package std_logic_signed;
package body std_logic_signed is
    function to_integer (s : std_logic_vector) return integer is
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
    function to_vector (arg, size : integer) return std_logic_vector is
        variable result : std_logic_vector(size-1 downto 0);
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
end package body std_logic_signed;
