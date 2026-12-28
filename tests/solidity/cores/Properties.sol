pragma solidity >=0.8.0;

contract Properties {
    uint256 n;
    uint256 asked;

    function add(uint8) external { n++; }
    function take(uint8) external { n = 0; }
    // As many views as others. A call of one is not worth much.
    function look(uint8) external view returns (uint256) { return n; }
    function same(uint8 x) external pure returns (uint8) { return x; }

    function invariant_true() external returns (bool) { n++; asked++; return asked == 1; }
    function invariant_false() external view returns (bool) { return n < 3; }
    function invariant_reverts() external view returns (bool) { require(n < 4, "too many"); return true; }
    function invariant_asserts() external view returns (bool) { assert(n < 5); return true; }
    // a test of another mode, which Medusa does not call either
    function optimize_n() external view returns (int256) { return int256(n); }
    // Medusa calls these like any other function
    function optimize_takes(uint8) external returns (int256) { return 0; }
    function optimize_unsigned() external returns (uint256) { return 0; }
    function invariant_returnsNothing() external {}
    function invariant_takes(uint8) external returns (bool) { return false; }
}

// By default only the handler is called.
contract Named {
    function handler() external {}
    function testOrder(uint8) external {}
    function setUp() external {}
    function failed() external view returns (bool) { return false; }
}

// No call changes anything, only time passes.
contract Waits {
    uint256 immutable start = block.timestamp;
    function no() external { revert("no"); }
    function invariant_early() external view returns (bool) { return block.timestamp < start + 1 weeks; }
}

// To Medusa the revert is a failure already, to the others only the assertion.
contract Later {
    uint256 n;
    function add(uint8) external { n++; }
    function invariant_later() external view returns (bool) { assert(n != 6); return n != 3 || n - 4 > 0; }
}
