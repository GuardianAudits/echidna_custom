pragma solidity >=0.8.0;

// Failures that each need one thing that a medusish worker does. Sum.sol has
// another one: the numbers of this source would be in its way. The budget is in
// the test. Neither is to be changed because the test fails.
contract Outcome {
    // 1. The last value that a call of this sequence returned. The time of the
    // calls and their number make it another one in each sequence.
    uint256 secret;
    function draw(uint256 salt) external returns (uint256) {
        secret = uint256(keccak256(abi.encode(secret, salt, block.timestamp, block.number)));
        return secret;
    }
    function guess(uint256 x) external { assert(secret == 0 || x != secret); }

    // 2. Twelve steps in this order, each with code of its own.
    uint256 height;
    function rung1() external { require(height == 0); height = 1; }
    function rung2() external { require(height == 1); height = 2; }
    function rung3() external { require(height == 2); height = 3; }
    function rung4() external { require(height == 3); height = 4; }
    function rung5() external { require(height == 4); height = 5; }
    function rung6() external { require(height == 5); height = 6; }
    function rung7() external { require(height == 6); height = 7; }
    function rung8() external { require(height == 7); height = 8; }
    function rung9() external { require(height == 8); height = 9; }
    function rung10() external { require(height == 9); height = 10; }
    function rung11() external { require(height == 10); height = 11; }
    function rung12() external { require(height == 11); height = 12; }
    function top() external { assert(height < 12); }
}
