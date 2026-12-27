// SPDX-License-Identifier: MIT
pragma solidity ^0.8.30;

/// A bug behind three steps. Finding it takes a constant of the code, a value in storage, and a
/// run that is kept and changed.
contract Planted {
    uint256 public stage;
    bytes32 public secret;
    bool public broken;

    function open(uint256 key) external {
        if (key == 271828182845904523 && stage == 0) stage = 1;
    }

    function choose(address who, uint96 amount) external {
        require(stage == 1, "closed");
        if (amount > 1 ether && amount % 7 == 3) {
            secret = keccak256(abi.encode(who, amount));
            stage = 2;
        }
    }

    function tell(bytes32 word) external {
        require(stage == 2, "nothing chosen");
        if (word == secret) broken = true;
    }

    function noise(uint256[] calldata words, string calldata name) external returns (uint256 sum) {
        for (uint256 i; i < words.length && i < 20; i++) sum ^= words[i];
        if (bytes(name).length > 30) stage = 0;
    }

    function holds() external view returns (bool) {
        return !broken;
    }
}
