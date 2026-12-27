// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

/// Ten immutables of four types.
contract Ten {
    uint8 immutable a;
    uint8 immutable b;
    uint8 immutable c;
    address immutable d;
    address immutable e;
    bool immutable f;
    bool immutable g;
    uint256 immutable h;
    uint256 immutable i;
    uint256 immutable j;

    constructor(uint8 small, address account, bool yes, uint256 large) {
        (a, b, c) = (small, small / 2, 7);
        (d, e) = (account, msg.sender);
        (f, g) = (yes, !yes);
        (h, i, j) = (large, large / 3, block.timestamp);
    }

    function get(uint256 x) external view returns (uint256 total) {
        if (x > h) total += a;
        if (f) total += b;
        if (g) total += c;
        if (msg.sender == d || msg.sender == e) total += 1;
        for (uint256 k; k < 3; k++) total += (i ^ j) & 0xff;
    }
}

/// These two differ only in one small constant.
contract HashesOne {
    uint8 immutable a;

    constructor(uint8 a_) {
        a = a_;
    }

    function get(uint256 x) external view returns (uint256) {
        return x > 3 ? a : uint256(keccak256(abi.encode(x, uint8(1))));
    }
}

contract HashesFive {
    uint8 immutable a;

    constructor(uint8 a_) {
        a = a_;
    }

    function get(uint256 x) external view returns (uint256) {
        return x > 3 ? a : uint256(keccak256(abi.encode(x, uint8(5))));
    }
}

/// Stops before it copies its code, unless the argument is small.
contract Picky {
    uint8 immutable a;

    constructor(uint256 a_) {
        require(a_ < 10);
        a = uint8(a_);
    }

    function get(uint256) external view returns (uint8) {
        return a;
    }
}
