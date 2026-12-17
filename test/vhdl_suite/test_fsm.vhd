-- test_fsm.vhd
entity test_fsm is
end entity;

architecture sim of test_fsm is
  type state_t is (IDLE, S1, S2, DONE);
  signal state, next_state : state_t := IDLE;
  signal clk : bit := '0';
  signal input : bit := '0';
  signal output : bit := '0';
begin
  -- Clock generator
  process
  begin
    clk <= not clk;
    wait for 500 ps;
  end process;
  
  -- State register
  process(clk)
  begin
    if clk'event and clk = '1' then
      state <= next_state;
    end if;
  end process;
  
  -- Next state & output logic
  process(state, input)
  begin
    next_state <= state;
    output <= '0';
    case state is
      when IDLE =>
        if input = '1' then
          next_state <= S1;
        end if;
      when S1 =>
        if input = '0' then
          next_state <= S2;
        else
          next_state <= IDLE;
        end if;
      when S2 =>
        if input = '1' then
          next_state <= DONE;
        else
          next_state <= IDLE;
        end if;
      when DONE =>
        output <= '1';
        next_state <= IDLE;
    end case;
  end process;
  
  -- Testbench
  process
  begin
    -- Initial wait for delta cycles to settle
    wait for 100 ps;
    
    -- Feed sequence 1, 0, 1 to reach DONE state
    -- We want to apply inputs just after the falling edge to be ready for rising edge
    wait until clk'event and clk = '0';
    input <= '1'; 
    wait until clk'event and clk = '0';
    input <= '0'; 
    wait until clk'event and clk = '0';
    input <= '1'; 
    wait until clk'event and clk = '0';
    input <= '0'; 
    
    -- Wait for the state to update to DONE and combinational logic to update output
    wait for 200 ps; 
    assert output = '1' report "FAILED: FSM Sequence Output" severity error;
    
    wait until clk'event and clk = '1';
    wait for 200 ps;
    assert output = '0' report "FAILED: FSM Reset" severity error;
    
    report "PASSED: Finite State Machine";
    
    -- Terminate simulation
    wait;
  end process;
end architecture;
