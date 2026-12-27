// Contracts made with other constructor arguments each time, so that every
// creation code has a hash of its own. In the coverage each is one contract.
contract Known {
    uint256 public value;
    bytes public data;

    constructor(uint256 value_, bytes memory data_) {
        value = value_;
        data = data_;
    }
}

contract Arguments {
    uint256 public made;

    // Two creation codes that the build does not know. They keep their argument
    // in slot 0 and return a runtime code of 8 bytes: one answers with slot 0,
    // the other with 7. Behind them is metadata as solc writes it.
    bytes constant STORED = hex"60208038035f395f515f55675f545f5260205ff35f5260086018f3fe";
    bytes constant SEVEN = hex"60208038035f395f515f556760075f5260205ff35f5260086018f3fe";
    bytes constant METADATA = hex"a2646970667358221220111111111111111111111111111111111111111111111111111111111111111164736f6c634300081c0033";

    function answer(bytes memory code, uint256 argument) internal returns (uint256) {
        bytes memory creation = abi.encodePacked(code, METADATA, argument);
        address at;
        assembly {
            at := create(0, add(creation, 32), mload(creation))
        }
        (, bytes memory out) = at.call("");
        return abi.decode(out, (uint256));
    }

    // Three contracts with arguments that nobody used before.
    function make(uint256 value, bytes calldata data) external {
        made++;
        value ^= made;
        Known known = new Known(value, data);
        assert(known.value() == value && keccak256(known.data()) == keccak256(data));
        assert(answer(STORED, value) == value);
        assert(answer(SEVEN, value) == 7);
    }
}
