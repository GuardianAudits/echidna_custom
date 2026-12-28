// Contracts for the tests of Tests/FoundryWorkers.hs.
pragma solidity >=0.8.0;

// What a declaration can have.
contract Declared {
    struct Pair { uint256 a; address[] b; }
    enum Color { Red, Green }

    event Moved(address indexed who, uint256 amount);
    event Raw(bytes32 word) anonymous;

    function plain(uint8 x, int96 y) external {}
    function pay(Pair[] calldata pairs, Color color) external payable returns (uint256, bytes memory) {
        emit Moved(msg.sender, msg.value + pairs.length + uint256(color));
        return (1, "");
    }
    function many(bytes4 a, string calldata b, bool[2][] calldata c) external returns (Pair memory pair) { emit Raw(a); }
    function look() external view returns (uint256) { return address(this).balance; }
}

// A failure behind three steps: a number of the source, a value of the storage,
// and a sequence that is kept and changed.
contract Planted {
    uint256 stage;
    bytes32 public secret;

    function open(uint256 key) external { if (key == 271828182845904523 && stage == 0) stage = 1; }

    function choose(address who, uint96 amount) external {
        require(stage == 1);
        if (amount > 1 ether && amount % 7 == 3) {
            secret = keccak256(abi.encode(who, amount));
            stage = 2;
        }
    }

    function tell(bytes32 word) external {
        require(stage == 2);
        assert(word != secret);
    }

    function noise(uint256[] calldata words, string calldata name) external returns (uint256 sum) {
        for (uint256 i; i < words.length && i < 20; i++) sum ^= words[i];
        if (bytes(name).length > 30) stage = 0;
    }
}

interface Cheats {
    function assume(bool ok) external pure;
    function toString(uint256 n) external pure returns (string memory);
}

// Many of its calls cannot run in evm2.
contract ForHevm {
    Cheats constant vm = Cheats(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D);
    uint256 count;

    function text(uint256 n) external returns (uint256) { count += bytes(vm.toString(n)).length; return count; }
    function assumed(uint8 n) external { vm.assume(n > 100); count++; }
    function plain(uint256 n) external { require(n > 5); count++; }
    function boom(uint256 n) external { vm.toString(n); assert(count < 50); }
}

// A number that the next call needs and that is in no storage, no source and no
// comparison: only what a function returned or an event says has it.
contract Tickets {
    event Sold(uint256 number);
    uint256 count;
    mapping(uint256 => bool) bought;
    mapping(uint256 => bool) sold;

    function next() internal returns (uint256) { return uint256(keccak256(abi.encode(++count, address(this)))); }
    function buy() external returns (uint256 number) { number = next(); bought[number] = true; }
    function sell() external { uint256 number = next(); sold[number] = true; emit Sold(number); }
    function useBought(uint256 number) external { assert(!bought[number]); }
    function useSold(uint256 number) external { assert(!sold[number]); }
}

// Two failures, the second one only after the first.
contract Failures {
    event AssertionFailed(string);
    uint256 public stage;

    function first(uint256 key) external {
        if (key == 314159265358979323) { stage = 1; emit AssertionFailed("first"); }
    }
    function second(uint256 key) external {
        if (stage == 1 && key == 141421356237309504) { stage = 2; emit AssertionFailed("second"); }
    }

    function echidna_first() external view returns (bool) { return stage == 0; }
    function echidna_second() external view returns (bool) { return stage < 2; }
    function echidna_never() external pure returns (bool) { return true; }
}

// Failures that every kind of worker finds. Only foundry workers ask the invariant,
// for the others it is a call.
contract TwoFailures {
    uint256 sum;
    uint256 checks;

    function add(uint8 n) external { if (n > 100) sum = 1; }
    function check(uint8 n) external { checks++; assert(n != 77); }
    function invariant_small() external view { assert(sum == 0); }
}

// A value to make as large as possible.
contract Raise {
    int256 best;

    function raise(uint64 by) external { if (int256(uint256(by)) > best && by % 3 == 0) best = int256(uint256(by)); }
    function echidna_best() external view returns (int256) { return best; }
}

contract Child {
    function end() external { selfdestruct(payable(msg.sender)); }
}

// Contracts that come and go in a sequence.
contract Selfdestructs {
    Child child;
    uint256 ended;

    function make() external { child = new Child(); }
    function end() external { child.end(); ended++; }
    function many(uint8 n) external { assert(n != 77 || ended < 2); }
}

// A failure that no run reaches from setUp: it takes more steps than a run has calls.
contract Deep {
    uint256 stage;
    uint256 last;
    mapping(address => uint256) steps;
    Child[] children;

    function step(uint8 n) external payable {
        steps[msg.sender] += n;
        require(n % 4 != 0 && block.timestamp >= last);
        last = block.timestamp;
        if (++stage % 10 == 0) children.push(new Child());
    }
    function deep() external view { assert(stage < 110); }
}

// Names that mean something to Foundry.
contract Reserved {
    bool public IS_TEST = true;
    uint256 sum;

    function setUp() external { sum = 0; }
    function add(uint8 n) external { if (n > 100) sum = 1; }
    function look() external view returns (uint256) { return sum; }
    function testLook(uint8) external { sum = 0; }
    function fixtureAmount() external pure returns (uint8) { return 7; }
    function invariant_small() external returns (bool) { assert(sum == 0); return true; }
    function invariant_view() external view { assert(sum == 0); }
}

// No test contract of Foundry, although some names look like it.
contract Handlers {
    uint256 sum;

    function openOrder(uint8 n) external { sum = n; }
    function testOrder(uint8) external { sum = 2; }
    function invariantReset() external { assert(sum < 200); sum = 1; }
    function invariant_small() external { assert(sum < 100); sum = 0; }
}

// An invariant that fails only as Foundry sees it: by a division by zero.
contract Divides {
    uint256 public sum = 1;

    function add(uint8 n) external { require(n > 100); sum = 0; }
    function handler(uint8 n) external { sum = 100 / uint256(n % 2); }
    function invariant_share() external { require(1 / sum <= 1); }
}

// hevm cannot replace the code of a contract that is just being made.
contract Etches {
    constructor(address vm) {
        vm.call(abi.encodeWithSignature("etch(address,bytes)", address(this), hex"00"));
    }
}

// Calls that no engine here can run: evm2 leaves them to hevm because it does not
// know the cheatcode, and most of them stop hevm.
contract Impossible {
    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    uint256 count;

    function ask(uint8 n) external {
        if (n % 8 != 0) new Etches(vm);
        vm.call(abi.encodeWithSignature("noSuchCheatcode()"));
    }
    function plain() external { count++; }
    function boom() external { assert(count < 100); }
}

// Only a value that the enum has gets past the decoder of the arguments.
enum Size { Small, Large }

library Kinds {
    enum Kind { Open, Closed, Settled }
}

contract TakesEnums {
    struct Order { Kinds.Kind kind; uint256 amount; }

    function set(Kinds.Kind kind, Size size, uint8 plain) external {}
    function orders(Order[] calldata list) external {}
    function other(uint8 plain) external {}
}

// Time that only passes in calls that revert.
contract Clock {
    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    uint256 immutable start = block.timestamp;
    uint256 immutable first = block.number;

    function set(string memory cheat, uint256 to) internal {
        (bool done, ) = vm.call(abi.encodeWithSignature(cheat, to));
        assert(done);
    }
    function jump() external {
        set("warp(uint256)", block.timestamp + 1000 days);
        revert();
    }
    function climb() external {
        set("roll(uint256)", block.number + 1e9);
        revert();
    }
    function back() external {
        set("warp(uint256)", block.timestamp - 1);
        revert();
    }
    // evm2 leaves this one to hevm
    function jumpInHevm() external {
        set("warp(uint256)", block.timestamp + 1e12);
        vm.call(abi.encodeWithSignature("noSuchCheatcode()"));
        revert();
    }
    function rejected() external {
        set("warp(uint256)", block.timestamp + 1e15);
        vm.call(abi.encodeWithSignature("assume(bool)", false));
    }
    function late() external view { assert(block.timestamp < start + 900 days); }
    function high() external view { assert(block.number < first + 1e9); }
    function later() external view { assert(block.timestamp < start + 1e12); }
    function never() external view { assert(block.timestamp < start + 1e15); }
}

// The state after setUp has more than one address, for the dictionary.
contract Addresses {
    Child one = new Child();
    Child two = new Child();

    function which(bool first) external view returns (Child) { return first ? one : two; }
}

// slot 0 is read, slot 1 is read by a call that reverts, slot 2 is written, slot 3 is not used
contract Slots {
    uint256 read;
    uint256 readInVain;
    uint256 written;
    uint256 unused;

    function look() external returns (uint256) { written = 7; return read; }
    function lookInVain() external view { if (readInVain == 0) revert(); }
    function useAll() external { unused = 1; }
}

contract ReadsSlots {
    constructor() {
        Slots slots = new Slots();
        slots.look();
        try slots.lookInVain() { } catch { }
    }

    function act(uint256 x) external pure { assert(x != 5); }
}

// Reverted calls pass time, later ones find it. evm2 can run all of it.
contract Passing {
    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    uint256 immutable start = block.timestamp;
    uint256 immutable first = block.number;
    uint256 last = block.timestamp;
    uint256 seen;

    function set(string memory cheat, uint256 to) internal {
        (bool done, ) = vm.call(abi.encodeWithSignature(cheat, to));
        assert(done);
    }
    function ahead() external {
        set("warp(uint256)", block.timestamp + 100);
        set("roll(uint256)", block.number + 1000);
        revert();
    }
    // longer than the longest wait
    function jump() external { set("warp(uint256)", block.timestamp + 1000 days); revert(); }
    function climb() external { set("roll(uint256)", block.number + 1e9); revert(); }
    // the call that sets the time is the one that fails
    function lastOne(uint256 x) external {
        set("warp(uint256)", block.timestamp + 500 days);
        if (x % 7 == 3) assert(block.timestamp < start + 1400 days);
        revert();
    }
    function save() external { seen = block.timestamp; last = block.timestamp; }
    function late() external { assert(block.timestamp < start + 900 days); last = block.timestamp; }
    function high() external view { assert(block.number < first + 1e9); }
    // only after three jumps in a row
    function row() external {
        if (block.timestamp >= last + 2900 days) assert(false);
        last = block.timestamp;
    }
    // a state that a late call left, and the time itself
    function invariant_seen() external view { assert(seen < start + 1900 days); }
    function invariant_now() external view { assert(block.timestamp < start + 6000 days); }
}

// With sequences of one call there is no call after the jump.
contract OnlyThen {
    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    uint256 seen = block.timestamp;

    function jump() external {
        vm.call(abi.encodeWithSignature("warp(uint256)", block.timestamp + 1000 days));
        revert();
    }
    function look() external { seen = block.timestamp; }
    function invariant_now() external view { assert(block.timestamp < seen + 1000 days); }
}

// Every call but 'jump' ends the danger, and 'jump' works only within a day of 'arm'.
// So the invariant is broken only right after the jump, before the next call.
contract Between {
    address constant vm = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D;
    uint256 armed;

    function arm() external { armed = block.timestamp; }
    function rest() external { armed = 0; }
    function jump() external {
        if (armed == 0 || block.timestamp > armed + 1 days) { armed = 0; return; }
        vm.call(abi.encodeWithSignature("warp(uint256)", block.timestamp + 1000 days));
        revert();
    }
    function invariant_now() external view { assert(armed == 0 || block.timestamp < armed + 100 days); }
}
