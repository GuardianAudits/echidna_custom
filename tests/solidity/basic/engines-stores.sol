// Cheatcodes that write to accounts without code, and the calls after them.
// `engine: compare` must report nothing.
// These are not in Engines.sol: hevm drops the storage of an account without
// code, balance and nonce when a call touches it, and the pranks there do.
pragma solidity ^0.8.24;

interface Vm {
    function load(address, bytes32) external view returns (bytes32);
    function store(address, bytes32, bytes32) external;
    function deal(address, uint256) external;
    function assume(bool) external;
}

contract Stores {
    Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D);
    mapping(uint256 => uint256) many;

    function bare(uint8 k) internal pure returns (address) { return address(uint160(uint256(keccak256(abi.encode(k % 3, "bare"))))); }
    function storeBare(uint8 k, uint256 v) external { vm.store(bare(k), bytes32(uint256(7)), bytes32(v)); }
    function loadBare(uint8 k) external { many[1] = uint256(vm.load(bare(k), bytes32(uint256(7)))); }
    function storeCheat(uint256 v) external { vm.store(address(vm), bytes32(uint256(7)), bytes32(v)); }
    function loadCheat() external { many[2] = uint256(vm.load(address(vm), bytes32(uint256(7)))); }
    function dealCheat(uint96 v) external { vm.deal(address(vm), uint256(v) + 1); }
    // assume is not known to evm2, so hevm runs this call
    function refused(uint256 x) external { many[3] = x; vm.assume(x % 3 != 7); many[4] = x; }
    function plain(uint256 x) external { many[5] = x; }
}
