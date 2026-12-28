pragma solidity >=0.8.0;

// See Outcome.sol. This source has no other numbers.
contract Sum {
    // The sum of two constants, in a type that neither fits in.
    uint256 constant A = 0x3b7e151628aed2a6abf7158809cf4f3c762e7160f38b4da56a784d9045190cfe;
    uint256 constant B = 0x243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89;
    function narrow(uint64 x) external { unchecked { assert(x != uint64(A + B)); } }
}
