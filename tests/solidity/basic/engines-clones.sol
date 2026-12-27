// Clones with data behind their code, built as the library
// ClonesWithImmutableArgs builds them. Every clone has a code hash of its own.
// In the coverage all clones of one implementation are one contract.
contract Counter {
    uint256 public n;

    function poke() external returns (uint256) {
        return ++n;
    }
}

contract Constant {
    function poke() external pure returns (uint256) {
        return 7;
    }
}

contract Clones {
    address counter = address(new Counter());
    address constant_ = address(new Constant());
    uint256 public made;

    // A proxy for the implementation that hands it the data with every call.
    function clone(address implementation, bytes memory data) internal returns (address at) {
        uint16 length = uint16(data.length + 2);
        bytes memory creation = abi.encodePacked(
            hex"61", uint16(55 + length), hex"3d81600a3d39f3",
            hex"3d3d3d3d363d3d3761", length, hex"603736393661", length, hex"013d73", implementation,
            hex"5af43d3d93803e603557fd5bf3", data, length
        );
        assembly {
            at := create(0, add(creation, 32), mload(creation))
        }
    }

    // Two clones that nobody made before, with data of different lengths.
    function make(bytes calldata data) external {
        require(data.length < 1000);
        made++;
        assert(Counter(clone(counter, data)).poke() == 1);
        assert(Counter(clone(constant_, abi.encodePacked(data, made))).poke() == 7);
    }
}
