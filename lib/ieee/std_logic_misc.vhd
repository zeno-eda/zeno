library ieee;
use ieee.std_logic_1164.all;
package std_logic_misc is
    function and_reduce(arg: std_logic_vector) return std_ulogic;
    function nand_reduce(arg: std_logic_vector) return std_ulogic;
    function or_reduce(arg: std_logic_vector) return std_ulogic;
    function nor_reduce(arg: std_logic_vector) return std_ulogic;
    function xor_reduce(arg: std_logic_vector) return std_ulogic;
    function xnor_reduce(arg: std_logic_vector) return std_ulogic;
end package std_logic_misc;
package body std_logic_misc is
    function and_reduce(arg: std_logic_vector) return std_ulogic is
        variable res : std_ulogic := '1';
    begin
        for i in arg'range loop
            res := res and arg(i);
        end loop;
        return res;
    end function;
    function or_reduce(arg: std_logic_vector) return std_ulogic is
        variable res : std_ulogic := '0';
    begin
        for i in arg'range loop
            res := res or arg(i);
        end loop;
        return res;
    end function;
    function nand_reduce(arg: std_logic_vector) return std_ulogic is
    begin
        return not and_reduce(arg);
    end function;
    function nor_reduce(arg: std_logic_vector) return std_ulogic is
    begin
        return not or_reduce(arg);
    end function;
    function xor_reduce(arg: std_logic_vector) return std_ulogic is
        variable res : std_ulogic := '0';
    begin
        for i in arg'range loop
            res := res xor arg(i);
        end loop;
        return res;
    end function;
    function xnor_reduce(arg: std_logic_vector) return std_ulogic is
    begin
        return not xor_reduce(arg);
    end function;
end package body std_logic_misc;
