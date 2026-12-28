// Numbers that stand only in the source, for the test of sourceNumbers.
pragma solidity >=0.8.0;

contract Numbers {
    uint256 constant X = 10_000;
    uint256 constant WAD = 10 ** 18;
    uint256 constant MILLION = 1_000_000e18;
    uint256 constant WEEKLY = 1 days + 7;
    uint256 constant TWICE = X * 2;

    function check(uint256 n, string calldata text) external pure {
        require(n < X || n > WAD && n < MILLION || n == WEEKLY || n == TWICE || n == type(uint64).max);
        require(keccak256(bytes(text)) != keccak256("a word"));
    }
}
