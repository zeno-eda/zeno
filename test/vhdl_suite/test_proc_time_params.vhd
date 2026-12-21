library ieee;
use ieee.std_logic_1164.all;

-- Regression test for static scalar delay parameter specialization in
-- procedures (wait for / after), static std.env.resolution_limit,
-- static std_logic lookup-table evaluation (not '1' = '0'), and
-- LICM entry-block preheader ordering in destructSSA.
entity test_proc_time_params is
end entity test_proc_time_params;

architecture sim of test_proc_time_params is
    constant SIM_RES : delay_length := std.env.resolution_limit;
    constant NOT_ONE : std_logic := not '1';
    constant NOT_ZERO : std_logic := not '0';

    signal clk   : std_logic := '0';
    signal reset : std_logic := '0';

    procedure gen_clock (
        signal   Clk       : inout std_logic;
        constant Period    : in    time;
        constant DutyCycle : in    real      := 0.5;
        constant Offset    : in    time      := 0 sec;
        constant ClkActive : in    std_logic := '1'
    ) is
        constant ACTIVE_TIME    : time      := Period * DutyCycle;
        constant INACTIVE_VALUE : std_logic := not ClkActive;
    begin
        if Clk = 'U' then
            Clk <= INACTIVE_VALUE;
        end if;
        if Offset > 0 sec then
            wait for Offset;
        end if;
        Clk <= ClkActive, INACTIVE_VALUE after ACTIVE_TIME, ClkActive after Period;
        wait for Period;
        loop
            Clk <= INACTIVE_VALUE after ACTIVE_TIME, ClkActive after Period;
            wait for Period;
        end loop;
    end procedure gen_clock;

    procedure gen_reset (
        signal   Reset       : out std_logic;
        constant ResetActive : in  std_logic;
        signal   Clk         : in  std_logic;
        constant Period      : in  time;
        constant tpd         : in  time      := 0 ns;
        constant ClkActive   : in  std_logic := '1'
    ) is
    begin
        wait until Clk = ClkActive and Clk'last_value = not ClkActive;
        Reset <= ResetActive after tpd;
        wait for Period - SIM_RES;
        wait until Clk = ClkActive;
        Reset <= not ResetActive after tpd;
        wait;
    end procedure gen_reset;

    procedure wait_for_clocks (
        signal   Clk              : in std_logic;
        constant NumberOfClocks   : in natural   := 1;
        constant ClkActive        : in std_logic := '1'
    ) is
    begin
        for i in 1 to NumberOfClocks loop
            wait on Clk until Clk ?= ClkActive;
        end loop;
    end procedure wait_for_clocks;

    procedure wait_for_delay_and_clk (
        signal   Clk       : in std_logic;
        constant Delay     : in delay_length;
        constant ClkActive : in std_logic := '1'
    ) is
    begin
        if Delay > SIM_RES then
            wait for Delay - SIM_RES;
        end if;
        wait on Clk until Clk ?= ClkActive;
    end procedure wait_for_delay_and_clk;
begin
    gen_clock(Clk => clk, Period => 10 ns);
    gen_reset(Reset => reset, ResetActive => '1', Clk => clk, Period => 20 ns, tpd => 0 ns);

    main : process
    begin
        -- First statement is `wait until reset = '1'` to exercise LICM
        -- hoisting a preheader before block 0.
        wait until reset = '1';
        assert NOT_ONE = '0' report "static not '1' should be '0'" severity failure;
        assert NOT_ZERO = '1' report "static not '0' should be '1'" severity failure;
        assert SIM_RES = 1 fs report "resolution_limit should be 1 fs" severity failure;
        assert now = 0 fs report "reset should assert at 0 fs" severity failure;

        wait until reset = '0';
        assert now = 20 ns report "reset should deassert at 20 ns" severity failure;

        wait_for_clocks(clk, 2);
        assert now = 40 ns report "2 clocks after 20 ns should be 40 ns" severity failure;

        wait_for_delay_and_clk(clk, 15 ns);
        assert now = 60 ns report "15 ns delay then rising clk after 40 ns should be 60 ns" severity failure;

        report "PASSED: test_proc_time_params";
        std.env.stop(0);
    end process main;
end architecture sim;
