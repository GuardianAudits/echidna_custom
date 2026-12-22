pragma solidity >=0.8.24;

interface Vm {
    function warp(uint256) external;
    function startPrank(address) external;
    function label(address, string calldata) external;
    function setEnv(string calldata, string calldata) external;
    function envUint(string calldata) external returns (uint256);
    function ffi(string[] calldata) external returns (bytes memory);
    function createFork(string calldata) external returns (uint256);
    function record() external;
}

contract Child {
    uint256 public v;
    constructor(uint256 x) { v = x; }
}

contract Bomb {
    constructor() { selfdestruct(payable(msg.sender)); }
}

// Stands in for a contract of an RPC fork: the tests put its code and slots
// into the fetch cache.
contract Remote {
    uint256 public first;
    uint256 public second;
    function set(uint256 x) public { second = x; }
}

contract MinimizeTarget {
    event Reached(uint256 a, uint256 b);
    event Junk(uint256 indexed x);
    event AssertFail(uint256 got);
    error Custom(uint256);

    Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D);
    address constant REMOTE = address(0xfeed);

    uint256 public a;
    uint256 public b;
    uint256 public c;
    uint256 public counter;
    uint256 start;
    address public child;

    constructor() payable { start = block.timestamp; }

    // Calls that may or may not matter
    function noop() public {}
    function look() public view returns (uint256) { return a + b + c; }
    function failing(uint256 x) public { a = x; require(x > type(uint256).max - 1, "no"); }
    function setA(uint256 x) public { a = x; }
    function setB(uint256 x) public { b = x; }
    function setC(uint256 x) public { c = x; }
    function incC() public { c += 1; }
    function decC() public { c -= 1; }
    function count() public { counter++; }
    function copyAtoB() public { b = a; }
    function ensure() public { if (counter == 0) counter = 1; }
    function make(uint256 x) public { child = address(new Child(x)); }
    function forgetChild() public { child = address(0); }
    function pay(address payable to, uint256 amount) public { to.transfer(amount); }
    function temporary(uint256 x) public { assembly { tstore(0, x) } }
    function say(uint256 x) public { emit Junk(x); }
    function warp(uint256 t) public { vm.warp(t); }
    function name() public { vm.label(address(this), "me"); }
    function setX(string calldata x) public { vm.setEnv("MINIMIZE_TEST_X", x); }
    function leavePrank() public { vm.startPrank(address(0xbeef)); }
    function openFork() public { vm.createFork("x"); }
    function bomb() public { new Bomb(); }
    function readRemote() public returns (uint256) { return Remote(REMOTE).second(); }
    function writeRemote(uint256 x) public { Remote(REMOTE).set(x); }
    function copyRemote() public { a = Remote(REMOTE).second(); }
    function command(string calldata file) public { touch(file); }
    // Runs a command only if a is 0.
    function commandUnlessA(string calldata file) public { if (a == 0) touch(file); }
    function touch(string memory file) internal {
        string[] memory cmd = new string[](2);
        cmd[0] = "touch";
        cmd[1] = file;
        vm.ffi(cmd);
    }

    // Targets, each showing a different part of the outcome
    function both() public { if (a == 7 && b == 9) emit Reached(a, b); }
    function value() public view returns (uint256) { return a; }
    function logs() public { emit Reached(a, 0); }
    function topic() public { emit Junk(a); }
    function reverts() public view { revert Custom(a); }
    function kind() public view { require(a == 7); }
    function branch() public view { uint256 x; if (a == 7) x = 1; }
    function asserts() public view { assert(a != 7); }
    function breaks() public { emit AssertFail(a); assert(false); }
    function innerRevert() public { try this.breaks() {} catch {} }
    function late() public { if (block.timestamp >= start + 100) emit Reached(1, 1); }
    function blockNumber() public view returns (uint256) { return block.number; }
    function blockTime() public view returns (uint256) { return block.timestamp; }
    function valueAndTime() public view returns (uint256, uint256) { return (a, block.timestamp); }
    function cleanC() public { c = 0; counter = 1; }
    function cleanCounter() public { counter = 0; }
    function clean() public { if (a == 7 && b == 9 && c == 0 && counter == 0 && child != address(0)) emit Reached(1, 1); }
    // c is 1 if called too early
    function settle(uint256 delay) public { c = block.timestamp < start + delay ? 1 : 0; }
    function finish(uint256 delay) public {
        uint256 passed = block.timestamp - start;
        if (a == 7 && c == 0 && passed >= delay && (passed / 100) % 2 == 0) emit Reached(1, 1);
    }
    function creates() public { emit Reached(uint160(address(new Child(1))), 0); }
    function balance() public view returns (uint256) { return address(this).balance; }
    function readTemporary() public returns (uint256 x) { assembly { x := tload(0) } }
    function whoami() public view returns (address) { return msg.sender; }
    function askSelf() public view returns (address) { return this.whoami(); }
    function readX() public returns (uint256) { return vm.envUint("MINIMIZE_TEST_X"); }
    function remote() public returns (uint256) { return Remote(REMOTE).first() + Remote(REMOTE).second(); }
    function counted() public { require(counter == 1); emit Reached(counter, 0); }
    // Uses most things a leftover of the previous transaction could disturb.
    function probe() public returns (bytes32) {
        vm.record();
        Child k = new Child(a);
        a = a + 1;
        emit Reached(a, uint160(this.whoami()));
        emit Junk(a);
        return keccak256(abi.encode(k.v(), msg.sender, tx.origin, address(this).balance, block.timestamp, gasleft()));
    }
}
