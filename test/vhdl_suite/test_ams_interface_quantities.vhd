-- test_ams_interface_quantities.vhd
entity ams_amplifier is
    generic (gain : real := 5.0);
    port (quantity in_q : in real; quantity out_q : out real);
end entity;

architecture beh of ams_amplifier is
begin
    out_q == in_q * gain;
end architecture;

entity test_ams_interface_quantities is
end entity;

architecture sim of test_ams_interface_quantities is
    quantity v_sig : real := 2.0;
    quantity v_amped : real := 0.0;
begin
    v_sig == 2.0;

    amp1 : entity work.ams_amplifier(beh)
        generic map (gain => 5.0)
        port map (in_q => v_sig, out_q => v_amped);

    process
    begin
        wait for 10 fs;
        assert abs(v_amped - 10.0) < 0.1 report "FAIL: amplifier output mismatch" severity error;

        report "PASSED: VHDL-AMS interface quantities";
        wait;
    end process;
end architecture;
