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
    // Medusa calls these like any other function
    function invariant_returnsNothing() external {}
    function invariant_takes(uint8) external returns (bool) { return false; }
}

// No call changes anything, only time passes.
contract Waits {
    uint256 immutable start = block.timestamp;
    function no() external { revert("no"); }
    function invariant_early() external view returns (bool) { return block.timestamp < start + 1 weeks; }
}
