library ieee;
use ieee.math_real.all;
package math_complex is
    type complex is record
        re : real;
        im : real;
    end record complex;
    type complex_polar is record
        mag : real;
        arg : real;
    end record complex_polar;
    constant i : complex := (0.0, 1.0);
    constant j : complex := (0.0, 1.0);
    constant MATH_C_ZERO : complex := (0.0, 0.0);
    constant MATH_C_ONE  : complex := (1.0, 0.0);
    -- Binary Operators
    function "+" (l, r : complex) return complex;
    function "-" (l, r : complex) return complex;
    function "*" (l, r : complex) return complex;
    function "/" (l, r : complex) return complex;
    function "+" (l : complex; r : real) return complex;
    function "+" (l : real; r : complex) return complex;
    function "-" (l : complex; r : real) return complex;
    function "-" (l : real; r : complex) return complex;
    function "*" (l : complex; r : real) return complex;
    function "*" (l : real; r : complex) return complex;
    function "/" (l : complex; r : real) return complex;
    function "/" (l : real; r : complex) return complex;
    -- Unary Operators
    function "+" (l : complex) return complex;
    function "-" (l : complex) return complex;
    function "abs" (l : complex) return real;
    -- Complex Functions
    function conj (z : complex) return complex;
    function sqrt (z : complex) return complex;
    function exp (z : complex) return complex;
    function log (z : complex) return complex;
    function sin (z : complex) return complex;
    function cos (z : complex) return complex;
    -- Conversion Functions
    function complex_to_polar (z : complex) return complex_polar;
    function polar_to_complex (z : complex_polar) return complex;
end package math_complex;
package body math_complex is
    function "+" (l, r : complex) return complex is begin return (l.re + r.re, l.im + r.im); end;
    function "-" (l, r : complex) return complex is begin return (l.re - r.re, l.im - r.im); end;
    function "*" (l, r : complex) return complex is begin return (l.re * r.re - l.im * r.im, l.re * r.im + l.im * r.re); end;
    function "/" (l, r : complex) return complex is variable denom : real := r.re * r.re + r.im * r.im; begin return ((l.re * r.re + l.im * r.im) / denom, (l.im * r.re - l.re * r.im) / denom); end;
    function "+" (l : complex; r : real) return complex is begin return (l.re + r, l.im); end;
    function "+" (l : real; r : complex) return complex is begin return (l + r.re, r.im); end;
    function "-" (l : complex; r : real) return complex is begin return (l.re - r, l.im); end;
    function "-" (l : real; r : complex) return complex is begin return (l - r.re, -r.im); end;
    function "*" (l : complex; r : real) return complex is begin return (l.re * r, l.im * r); end;
    function "*" (l : real; r : complex) return complex is begin return (l * r.re, l * r.im); end;
    function "/" (l : complex; r : real) return complex is begin return (l.re / r, l.im / r); end;
    function "/" (l : real; r : complex) return complex is variable denom : real := r.re * r.re + r.im * r.im; begin return ((l * r.re) / denom, (-l * r.im) / denom); end;
    function "+" (l : complex) return complex is begin return l; end;
    function "-" (l : complex) return complex is begin return (-l.re, -l.im); end;
    function "abs" (l : complex) return real is begin return sqrt(l.re * l.re + l.im * l.im); end;
    function conj (z : complex) return complex is begin return (z.re, -z.im); end;
    function sqrt (z : complex) return complex is variable r : real := abs(z); variable u, v : real; begin if z.re = 0.0 and z.im = 0.0 then return (0.0, 0.0); elsif z.re >= 0.0 then u := sqrt((r + z.re) / 2.0); v := z.im / (2.0 * u); return (u, v); else if z.im >= 0.0 then v := sqrt((r - z.re) / 2.0); else v := -sqrt((r - z.re) / 2.0); end if; u := z.im / (2.0 * v); return (u, v); end if; end;
    function exp (z : complex) return complex is begin return (exp(z.re) * cos(z.im), exp(z.re) * sin(z.im)); end;
    function log (z : complex) return complex is begin return (log(abs(z)), atan2(z.im, z.re)); end;
    function sin (z : complex) return complex is begin return (sin(z.re) * cosh(z.im), cos(z.re) * sinh(z.im)); end;
    function cos (z : complex) return complex is begin return (cos(z.re) * cosh(z.im), -sin(z.re) * sinh(z.im)); end;
    function complex_to_polar (z : complex) return complex_polar is begin return (abs(z), atan2(z.im, z.re)); end;
    function polar_to_complex (z : complex_polar) return complex is begin return (z.mag * cos(z.arg), z.mag * sin(z.arg)); end;
end package body math_complex;
