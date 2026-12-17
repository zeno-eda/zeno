package standard is
    type boolean is (false, true);
    type bit is ('0', '1');
    type severity_level is (note, warning, error, failure);
    type character is (
        nul, soh, stx, etx, eot, enq, ack, bel,
        bs,  ht,  lf,  vt,  ff,  cr,  so,  si,
        dle, dc1, dc2, dc3, dc4, nak, syn, etb,
        can, em,  sub, esc, fs,  gs,  rs,  us,
        ' ', '!', '"', '#', '$', '%', '&', ''',
        '(', ')', '*', '+', ',', '-', '.', '/',
        '0', '1', '2', '3', '4', '5', '6', '7',
        '8', '9', ':', ';', '<', '=', '>', '?',
        '@', 'A', 'B', 'C', 'D', 'E', 'F', 'G',
        'H', 'I', 'J', 'K', 'L', 'M', 'N', 'O',
        'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W',
        'X', 'Y', 'Z', '[', '\', ']', '^', '_',
        '`', 'a', 'b', 'c', 'd', 'e', 'f', 'g',
        'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o',
        'p', 'q', 'r', 's', 't', 'u', 'v', 'w',
        'x', 'y', 'z', '{', '|', '}', '~', del
    );
    type integer is range -2147483648 to 2147483647;
    subtype natural is integer range 0 to 2147483647;
    subtype positive is integer range 1 to 2147483647;
    type real is range -1.0E308 to 1.0E308;
    type time is range -9223372036854775808 to 9223372036854775807
        units
            fs;
            ps = 1000 fs;
            ns = 1000 ps;
            us = 1000 ns;
            ms = 1000 us;
            sec = 1000 ms;
            min = 60 sec;
            hr = 60 min;
        end units;
    subtype delay_length is time range 0 fs to 9223372036854775807 fs;
    impure function now return delay_length;
    type string is array (positive range <>) of character;
    type bit_vector is array (natural range <>) of bit;
    type boolean_vector is array (natural range <>) of boolean;
    type integer_vector is array (natural range <>) of integer;
    type real_vector is array (natural range <>) of real;
    type time_vector is array (natural range <>) of time;
    type domain_type is (quiescent_domain, time_domain, frequency_domain);
    signal domain : domain_type := quiescent_domain;
    impure function frequency return real;
    type direction_t is (ascending, descending);
    type file_open_kind is (read_mode, write_mode, append_mode, read_write_mode);
    type file_open_status is (open_ok, status_error, name_error, mode_error);
    type file_open_state is (state_closed, state_open);
    attribute foreign : string;
    function minimum (l, r : integer) return integer;
    function maximum (l, r : integer) return integer;
    function minimum (l, r : real) return real;
    function maximum (l, r : real) return real;
    function minimum (l, r : time) return time;
    function maximum (l, r : time) return time;
end package standard;
package body standard is
    impure function now return delay_length is begin return 0 fs; end function;
    impure function frequency return real is begin return 0.0; end function;
    function minimum (l, r : integer) return integer is begin if l < r then return l; else return r; end if; end function;
    function maximum (l, r : integer) return integer is begin if l > r then return l; else return r; end if; end function;
    function minimum (l, r : real) return real is begin if l < r then return l; else return r; end if; end function;
    function maximum (l, r : real) return real is begin if l > r then return l; else return r; end if; end function;
    function minimum (l, r : time) return time is begin if l < r then return l; else return r; end if; end function;
    function maximum (l, r : time) return time is begin if l > r then return l; else return r; end if; end function;
end package body standard;
