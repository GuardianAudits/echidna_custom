// Both engines have to count every instruction of these calls equally often.
contract Child {
    uint256 immutable size;
    uint256 total;

    constructor(uint256 _size) {
        size = _size % 10;
        for (uint256 i; i < size; i++) total += i;
    }

    function sum(uint8 n) external returns (uint256) {
        for (uint256 i; i < n % 8 + size; i++) total += i;
        return total;
    }

    function fail(uint256 x) external {
        total = x;
        revert("child");
    }
}

contract Logic {
    uint256 total;

    function work(uint8 n) external {
        for (uint256 i; i < n % 8; i++) total += i;
        require(n % 5 != 0, "logic");
    }
}

contract Counts {
    uint256 total;
    Logic logic = new Logic();
    Child[] children;

    function loop(uint8 n) public {
        for (uint256 i; i < n; i++) total += i;
    }

    function revertsAtTheTop(uint256 x) public {
        total += 1;
        require(x % 2 == 0, "odd");
    }

    function revertsInside(uint8 n) public {
        try this.inner(n) { total += 1; } catch { total += 2; }
    }

    function inner(uint8 n) external {
        for (uint256 i; i < n % 8; i++) total += i;
        require(n % 3 != 0, "inner");
    }

    // INVALID ends the inner call and takes its gas
    function invalidInside() public {
        try this.stop() { total += 1; } catch { total += 2; }
    }

    function stop() external {
        total += 1;
        assembly { invalid() }
    }

    function helper(uint8 n) internal {
        for (uint256 i; i < n % 4; i++) total += i;
    }

    function helperFromTwoPlaces(uint8 n) public {
        helper(n);
        total += 1;
        helper(n / 4);
    }

    function recursion(uint8 n) public {
        total += 1;
        if (n % 16 > 0) recursion(n % 16 - 1);
    }

    function recursionThroughCalls(uint8 n) public {
        total += 1;
        if (n % 8 > 0) this.recursionThroughCalls(n % 8 - 1);
    }

    function throughDelegatecall(uint8 n) public {
        (bool ok,) = address(logic).delegatecall(abi.encodeCall(Logic.work, (n)));
        if (ok) total += 1;
    }

    function makeChild(uint256 size) public {
        children.push(new Child(size));
    }

    function callChild(uint256 which, uint8 n) public {
        if (children.length > 0) total += children[which % children.length].sum(n);
    }

    function childFails(uint256 which, uint256 x) public {
        children[which % children.length].fail(x);
    }
}
