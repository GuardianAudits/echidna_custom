// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

struct OrderParams {
    uint256 triggerPrice;
    uint256 acceptablePrice;
    uint256 minOutput;
    uint256 validFrom;
    uint8 orderType; // 0 = Market, 1 = Limit, 2 = StopLoss
}

// One store for the numbers of the whole protocol.
contract VaultDataStore {
    mapping(bytes32 => uint256) private uintValues;

    function setUint(bytes32 key, uint256 val) external { uintValues[key] = val; }
    function getUint(bytes32 key) external view returns (uint256) { return uintValues[key]; }
}

contract PerpOrderEngine {
    bytes32 private constant INDEX_PRICE_KEY = keccak256("INDEX_PRICE");
    uint256 private constant MARKETS = 64;

    VaultDataStore public store;
    bool public settledExact;
    bool private orderOpen;

    constructor(VaultDataStore _store) {
        store = _store;
        // not zero, so that each refresh is a write in place
        for (uint256 market = 0; market < MARKETS; market++) store.setUint(_priceKey(market), 1);
    }

    // At least 2^128, so a price never fits orderType.
    function refreshIndexPrice(uint256 salt) external {
        for (uint256 market = 0; market < MARKETS; market++) {
            uint256 old = store.getUint(_priceKey(market));
            store.setUint(_priceKey(market), uint256(keccak256(abi.encode(salt, market, old))) | (uint256(1) << 128));
        }
        orderOpen = false;
    }

    function openOrder() external { orderOpen = true; }

    // An order settles at the price of any market, but only one that was opened at the present prices.
    function settleAtIndex(OrderParams calldata params) external {
        if (!orderOpen) return;
        for (uint256 market = 0; market < MARKETS; market++) {
            uint256 price = store.getUint(_priceKey(market));
            // the price of the constructor is easy to guess
            if (price != 1 && params.triggerPrice == price) settledExact = true;
        }
    }

    function _priceKey(uint256 market) private pure returns (bytes32) {
        return keccak256(abi.encode(INDEX_PRICE_KEY, market));
    }
}

// A harness that writes much more than the protocol under it. Between new prices and a
// settlement stands a createOrder, and that alone writes more new words than the 200 values
// that a worker remembers. A flood in the call that sets the prices would not always push
// them out: a worker does not know in which order one call wrote its values.
contract PerpNoisyHarness {
    struct OrderNote {
        uint256 id;
        uint256 account;
        uint256 createdAt;
        uint256 updatedAt;
        uint256 size;
        uint256 filled;
        uint256 limitPrice;
        uint256 triggerPrice;
        uint256 acceptablePrice;
        uint256 indexPrice;
        uint256 markPrice;
        uint256 entryPrice;
        uint256 collateral;
        uint256 leverage;
        uint256 minOutput;
        uint256 openFee;
        uint256 closeFee;
        uint256 borrowFee;
        uint256 fundingFee;
        uint256 executionFee;
        uint256 priceImpact;
        uint256 openInterest;
        uint256 validFrom;
        uint256 validTo;
    }

    uint256 private constant AUDIT_WORDS = 210;

    PerpOrderEngine private engine;
    OrderNote[] private orderNotes; // a getter for 24 fields is too deep for the stack
    uint256[] private auditLog;
    // a number of the harness that is written in place, as the price is
    uint256 private dynamicRefPrice = 1;

    constructor() {
        engine = new PerpOrderEngine(new VaultDataStore());
    }

    // No argument is written as it is: one of them could be the price, which would then
    // stand in the storage once more.
    function createOrder(uint256 size, uint256 limitPrice) external {
        dynamicRefPrice = uint256(keccak256(abi.encode(size, limitPrice, dynamicRefPrice))) | 1;
        _note();
        _audit();
        engine.openOrder();
    }

    function bumpIndexPrice(uint256 salt) external { engine.refreshIndexPrice(salt); }

    function settle(OrderParams calldata params) external { engine.settleAtIndex(params); }

    function echidna_never_exact_settle() external view returns (bool) {
        return !engine.settledExact();
    }

    // 24 words that were zero
    function _note() private {
        uint256 id = orderNotes.length;
        OrderNote storage note = orderNotes.push();
        note.id = _word(id, 0);
        note.account = _word(id, 1);
        note.createdAt = _word(id, 2);
        note.updatedAt = _word(id, 3);
        note.size = _word(id, 4);
        note.filled = _word(id, 5);
        note.limitPrice = _word(id, 6);
        note.triggerPrice = _word(id, 7);
        note.acceptablePrice = _word(id, 8);
        note.indexPrice = _word(id, 9);
        note.markPrice = _word(id, 10);
        note.entryPrice = _word(id, 11);
        note.collateral = _word(id, 12);
        note.leverage = _word(id, 13);
        note.minOutput = _word(id, 14);
        note.openFee = _word(id, 15);
        note.closeFee = _word(id, 16);
        note.borrowFee = _word(id, 17);
        note.fundingFee = _word(id, 18);
        note.executionFee = _word(id, 19);
        note.priceImpact = _word(id, 20);
        note.openInterest = _word(id, 21);
        note.validFrom = _word(id, 22);
        note.validTo = _word(id, 23);
    }

    // and 210 more
    function _audit() private {
        uint256 first = auditLog.length;
        for (uint256 i = 0; i < AUDIT_WORDS; i++) auditLog.push(_word(first, 24 + i));
    }

    // never zero, and another one for each place
    function _word(uint256 a, uint256 b) private pure returns (uint256) {
        return uint256(keccak256(abi.encode(a, b))) | 1;
    }
}
