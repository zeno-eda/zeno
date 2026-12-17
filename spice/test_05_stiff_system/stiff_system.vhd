-- Benchmark 05: Multi-rate Stiff Coupled DAE System (100:1 Eigenvalue Ratio)
entity stiff_system is
end entity;

architecture sim of stiff_system is
    signal u_in : real := 10.0;

    quantity x_fast : real := 0.0;
    quantity y_slow : real := 0.0;
    quantity z_coupled : real := 0.0;

    constant rate_fast : real := 5.0e9;
    constant rate_slow : real := 5.0e7;
    constant rate_mid : real := 2.5e8;
begin
    x_fast'dot == -rate_fast * (x_fast - u_in);
    y_slow'dot == -rate_slow * (y_slow - x_fast);
    z_coupled'dot == -rate_mid * (z_coupled - (x_fast + y_slow) * 0.5);

    process
    begin
        wait for 60 ns;
        wait;
    end process;
end architecture;
