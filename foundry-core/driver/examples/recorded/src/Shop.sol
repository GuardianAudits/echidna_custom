// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

/// Something of each kind that a core learns from: arguments of many types, values that are compared,
/// events, slots, a second contract, calls that revert, and time that passes in them.
contract Shop {
    enum Kind { Small, Large, Gone }
    struct Order { address buyer; uint96 amount; Kind kind; }
    event Sold(address indexed buyer, uint256 amount, bytes32 mark);

    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    Shelf public immutable shelf = new Shelf();
    uint256 immutable start = block.timestamp;
    Order[] orders;
    mapping(address => uint256) public paid;
    mapping(bytes32 => bool) used;
    uint256 public stage;

    function order(uint96 amount, Kind kind) external returns (uint256) {
        require(amount > 1000 && amount % 5 == 2, "amount");
        orders.push(Order(msg.sender, amount, kind));
        emit Sold(msg.sender, amount, keccak256(abi.encode(orders.length)));
        return orders.length;
    }
    function pay(uint256 number) external payable {
        Order storage o = orders[number % (orders.length + 1)];
        require(o.buyer == msg.sender, "not yours");
        paid[msg.sender] += msg.value + o.amount;
        if (paid[msg.sender] > 5 ether && stage == 0) stage = 1;
    }
    function store(int64 place, bytes calldata what, string calldata name) external {
        if (keccak256(bytes(name)) == keccak256("open the shelf") && stage == 1) stage = 2;
        shelf.put(place, what.length);
    }
    function redeem(bytes32 mark, address[] calldata friends, bytes4 tag) external returns (bytes32 next) {
        require(!used[mark], "used");
        used[mark] = true;
        for (uint256 i; i < friends.length && i < 5; i++) paid[friends[i]] ^= uint256(uint32(tag));
        next = keccak256(abi.encode(mark, block.number));
    }
    function close(Order calldata last, uint32[3] calldata code) external {
        require(block.timestamp > start + 30 days, "too early");
        if (stage == 2 && code[0] == 0xc0de && last.kind == Kind.Large) stage = 3;
        delete orders;
    }
    /// The time stays although the call reverts.
    function sleep(uint16 long) external {
        (bool done, ) = vm.call(abi.encodeWithSignature("warp(uint256)", block.timestamp + uint256(long) * 1 days));
        (bool also, ) = vm.call(abi.encodeWithSignature("roll(uint256)", block.number + long));
        require(done && also && long % 3 == 0, "slept badly");
    }
    function fail(uint256 x) external view {
        if (x > type(uint128).max) assert(shelf.total() < 40);
        revert(x == 77 ? "seventy seven" : "always");
    }
}

contract Shelf {
    mapping(int64 => uint256) public places;
    uint256 public total;

    function put(int64 place, uint256 size) external {
        require(place > -300 && place < 9000 && size != 0, "no such place");
        places[place] = size;
        total += size;
    }
}
