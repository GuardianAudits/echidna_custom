pragma solidity >=0.8.0 <0.9.0;

// Literals in all forms, for the reader of Echidna.SourceAnalysis.Literals.
// The numbers 101 to 110 are where none may be found.
/* 101 "102" */
contract Literals {
    uint256 constant DAY = 1 days;
    uint256 constant MANY = 1_000_000;
    uint256 constant HALF = 0.5 ether;
    uint256 constant POWER = 25e17 + 1.5e3;
    int256 constant BELOW = -77; /// 103
    address constant OWNER = 0x00000000000000000000000000000000DeaDBeef;
    bytes32 constant WORD = 0xff00000000000000000000000000000000000000000000000000000000000001;
    bytes constant BYTES = hex"1234" hex"5678";
    string constant WORLD = unicode"h\u00e9llo 104";
    string constant TWO = "one " 'and "two"';
    string constant URL = "http://example.org/*no comment*/";
    uint256[13] public fixedSize;
    uint24 constant MOST = type(uint24).max;

    function takes(uint24 most, address owner) external {}

    /** @dev 105 */
    function f(uint256 x1) external pure returns (uint256 y2) {
        require(x1 != 42, "not\t42\\");
        assembly ("memory-safe") {
            if lt(x1, 106) { mstore(0x6b, "}") }
            y2 := 108
        }
        y2 += x1 > 3 hours ? 7 : 0x2A;
        if (y2 == type(uint8).max) { y2 = uint256(uint160(address(0))); }
    }
}
