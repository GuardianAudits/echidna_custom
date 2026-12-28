// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

// The number that fulfil needs stands only in the storage.
contract Stored {
    uint128 wanted;
    function request(uint256 x) external { wanted = uint128(uint256(keccak256(abi.encode(x)))); }
    function fulfil(uint128 y) external { if (wanted != 0 && y == wanted) assert(false); }
}
