pragma solidity >=0.8.0;

// Two contracts with other numbers but the same steps. Both carry the same piece
// of old bytecode, which has metadata of its own: a165 "bzzr0" 5820 and a hash.
contract KidC {
    uint256 kept;
    function go(uint8 x) external { if (x == 7) kept = 1; }
    function old() external pure returns (bytes memory) {
        return hex"a165627a7a7230582000112233445566778899aabbccddeeff00112233445566778899aabbccddeeff0029";
    }
}

contract KidD {
    uint256 kept;
    function go(uint8 x) external { if (x == 7) kept = 2; }
    function old() external pure returns (bytes memory) {
        return hex"a165627a7a7230582000112233445566778899aabbccddeeff00112233445566778899aabbccddeeff0029";
    }
}

contract Carrier {
    function makeC(uint8 x) external { new KidC().go(x); }
    function makeD(uint8 x) external { new KidD().go(x); }
}
