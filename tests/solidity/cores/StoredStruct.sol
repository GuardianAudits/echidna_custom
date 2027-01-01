// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

struct OrderParams {
    uint256 triggerPrice;
    uint256 acceptablePrice;
    uint256 minOutput;
    uint256 validFrom;
    uint8 orderType; // 0 = Market, 1 = Limit, 2 = StopLoss
}

// The number that executeOrder needs stands only in the storage, and only a field of the
// struct takes it. It also fits sizeDelta, where it is of no use.
contract StoredStruct {
    // Without a getter: a fuzzer learns what a getter returns, and would not need the storage.
    uint256 private markPrice = 1;
    bool private triggered;

    // At least 2^128, so it never fits orderType. It is never zero, so each write is in place.
    function setOraclePrice(uint256 seed) external {
        markPrice = uint256(keccak256(abi.encode(seed, markPrice))) | (uint256(1) << 128);
    }

    function executeOrder(uint256 sizeDelta, OrderParams calldata params) external {
        require(sizeDelta > 0, "no size");
        require(params.orderType <= 2, "unknown order type");
        // the price of the constructor is easy to guess
        if (markPrice != 1 && params.triggerPrice == markPrice) triggered = true;
    }

    function echidna_no_exact_trigger() external view returns (bool) {
        return !triggered;
    }
}
