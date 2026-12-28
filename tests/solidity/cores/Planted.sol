pragma solidity ^0.8.0;

// The sum of two numbers of this source, in a type that neither fits in. They
// have to be read from the source text, since the test runs without Slither.
contract Planted {
    uint256 constant A = 0x3b7e151628aed2a6abf7158809cf4f3c762e7160f38b4da56a784d9045190cfe;
    uint256 constant B = 163960667679950000000000000000000000000077 seconds;
    function narrow(uint64 x) external { unchecked { assert(x != uint64(A + B)); } }
}
