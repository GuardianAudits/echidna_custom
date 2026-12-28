pragma solidity ^0.8.0;

contract Plain {
    uint256 public kept;
    constructor(uint256 salt) { kept = salt; }
}

contract Fixed {
    uint256 public immutable kept;
    constructor(uint256 salt) { kept = salt; }
}

// Contracts that differ only in what they were made with. For a medusish
// worker the second one is nothing new.
contract Maker {
    function plain(uint256 salt) external { require(new Plain(salt).kept() == salt); }
    function immutables(uint256 salt) external { require(new Fixed(salt).kept() == salt); }
    function again(uint256 salt) external { if (salt > 7) new Fixed(7); }
}
