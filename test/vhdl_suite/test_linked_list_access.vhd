entity test_linked_list_access is
end entity;

architecture sim of test_linked_list_access is
    -- Forward/Incomplete declaration of node
    type node;
    type node_ptr is access node;

    -- Complete declaration of node
    type node is record
        value : integer;
        next_node : node_ptr;
    end record;

begin
    process
        variable head : node_ptr := null;
        variable curr : node_ptr := null;
        variable temp : node_ptr := null;
    begin
        -- Create list: 10 -> 20 -> 30
        head := new node'(value => 10, next_node => null);
        curr := head;

        temp := new node'(value => 20, next_node => null);
        curr.next_node := temp;
        curr := temp;

        temp := new node'(value => 30, next_node => null);
        curr.next_node := temp;

        -- Traverse and verify values
        curr := head;
        assert curr /= null report "FAILED: head is null" severity error;
        assert curr.value = 10 report "FAILED: head value is " & integer'image(curr.value) severity error;

        curr := curr.next_node;
        assert curr /= null report "FAILED: second node is null" severity error;
        assert curr.value = 20 report "FAILED: second value is " & integer'image(curr.value) severity error;

        curr := curr.next_node;
        assert curr /= null report "FAILED: third node is null" severity error;
        assert curr.value = 30 report "FAILED: third value is " & integer'image(curr.value) severity error;

        curr := curr.next_node;
        assert curr = null report "FAILED: end of list is not null" severity error;

        report "PASSED: Linked List using Access Types";
        wait;
    end process;
end architecture;
