// Every handler does something where two EVMs could differ. `engine: compare` must report nothing.
pragma solidity ^0.8.24;

interface Vm {
    function prank(address) external;
    function startPrank(address) external;
    function stopPrank() external;
    function warp(uint256) external;
    function roll(uint256) external;
    function deal(address, uint256) external;
    function load(address, bytes32) external view returns (bytes32);
    function store(address, bytes32, bytes32) external;
    function sign(uint256, bytes32) external returns (uint8, bytes32, bytes32);
    function addr(uint256) external returns (address);
    function label(address, string calldata) external;
    function assume(bool) external;
    function expectRevert() external;
    function etch(address, bytes calldata) external;
    function toString(uint256) external returns (string memory);
    function toString(int256) external returns (string memory);
    function toString(address) external returns (string memory);
    function toString(bool) external returns (string memory);
    function toString(bytes32) external returns (string memory);
    function toString(bytes calldata) external returns (string memory);
}

contract Who {
    address public last;
    mapping(address => uint256) public seen;
    event Seen(address indexed who, uint256 value);
    constructor() payable { last = msg.sender; }
    function hit() external payable returns (address) { last = msg.sender; seen[msg.sender]++; emit Seen(msg.sender, msg.value); return msg.sender; }
    function look() external view returns (address) { return msg.sender; }
    function nested(Who other) external returns (address) { return other.hit(); }
    function fail(uint256 x) external { last = address(0); emit Seen(msg.sender, x); revert("no"); }
    function own(Vm vm, address a, Who other) external returns (address) { vm.prank(a); return other.hit(); }
}

contract Lib { address public last; function set() external returns (address) { last = msg.sender; return msg.sender; } }

contract Engines {
    Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D);
    address last;
    uint256 total;
    mapping(uint256 => uint256) many;
    uint256[] list;
    Who a; Who b; Lib lib;
    event AssertionFailed(string);
    event Note(uint256 indexed k, bytes data);

    constructor() payable { a = new Who(); b = new Who(); lib = new Lib(); }

    function plain(uint256 k, uint256 v) external { many[k % 50] = v; total += v % 1000; list.push(v); if (list.length > 40) delete list; }
    function clear(uint256 k) external { delete many[k % 50]; total = 0; }
    function prankOnce(address x) external { vm.prank(x); require(a.hit() == x); require(a.hit() == address(this)); }
    function prankView(address x) external { vm.prank(x); require(a.look() == x); }
    function prankMany(address x, uint8 n) external { vm.startPrank(x); for (uint256 i; i < n % 5; i++) a.hit(); vm.stopPrank(); b.hit(); }
    function prankNested(address x) external { vm.prank(x); a.nested(b); require(b.last() == address(a)); }
    function prankInner(address x, address y) external { vm.startPrank(x); a.own(vm, y, b); vm.stopPrank(); a.hit(); require(b.last() == y); }
    function prankFail(address x, uint256 v) external { vm.prank(x); try a.fail(v) {} catch {} a.hit(); }
    function prankDelegate(address x) external { vm.prank(x); (bool ok,) = address(lib).delegatecall(abi.encodeCall(Lib.set, ())); require(ok); a.hit(); }
    function prankPrecompile(address x, bytes calldata d) external { vm.prank(x); sha256(d); a.hit(); }
    function prankCreate(address x) external { vm.prank(x); Who w = new Who(); require(w.last() == x); vm.startPrank(x); new Who(); new Who{salt: bytes32(total)}(); vm.stopPrank(); }
    function prankValue(address x, uint96 v) external { vm.deal(x, uint256(v) + 1 ether); vm.prank(x); a.hit{value: v}(); }
    function prankPoor(address x, uint96 v) external { vm.deal(x, 0); vm.prank(x); (bool ok,) = address(a).call{value: uint256(v) + 1}(abi.encodeCall(Who.hit, ())); require(!ok); a.hit(); }
    function prankLeft(address x) external { vm.startPrank(x); }
    function time(uint32 t) external { vm.warp(block.timestamp + t % 1000); vm.roll(block.number + t % 77); many[block.timestamp % 50] = block.number; }
    function timeRevert(uint32 t) external { vm.warp(block.timestamp + t); many[1] = t; revert("time"); }
    function env() external { many[3] = uint256(blockhash(block.number - 1)); many[4] = uint256(uint160(address(block.coinbase))) + block.chainid + block.basefee; many[5] = block.gaslimit; many[6] = block.prevrandao; many[7] = uint256(blockhash(block.number)); many[8] = uint256(uint160(tx.origin)) + tx.gasprice; }
    function slots(uint256 k, uint256 v) external { bytes32 s = keccak256(abi.encode(k % 50, uint256(2))); vm.store(address(this), s, bytes32(v)); require(uint256(vm.load(address(this), s)) == v); }
    function signs(uint256 k, bytes32 h) external { k = k % 1e20 + 1; (uint8 v, bytes32 r, bytes32 s) = vm.sign(k, h); require(ecrecover(h, v, r, s) == vm.addr(k)); many[9] = uint256(r) ^ uint256(s) ^ v; }
    function names(uint256 u, int256 i, address x, bytes calldata d) external { vm.label(x, "x"); emit Note(u, bytes(vm.toString(u))); emit Note(1, bytes(vm.toString(i))); emit Note(2, bytes(vm.toString(x))); emit Note(3, bytes(vm.toString(u > 5))); emit Note(4, bytes(vm.toString(bytes32(u)))); emit Note(5, bytes(vm.toString(d))); }
    function assumes(uint256 x) external { many[10] = x; vm.assume(x % 3 == 0); many[11] = x; }
    function expects(uint256 x) external { vm.expectRevert(); a.fail(x); }
    function etches(uint256 x) external { address t = address(uint160(0xE7C4)); vm.etch(t, x % 2 == 0 ? address(a).code : address(lib).code); many[12] = t.code.length; }
    function creates(bytes32 s) external { try new Who{salt: s}() returns (Who w) { many[13] = uint160(address(w)); w.hit(); } catch { many[13] = 1; } try new Who{salt: s}() { many[14] = 1; } catch { many[14]++; } }
    function money(address payable x, uint96 v) external { (bool ok,) = x.call{value: v}(""); many[15] = (ok ? 1 : 0) + x.balance; }
    function empty(address x) external { many[16] = x.code.length; many[17] = uint256(x.codehash); many[18] = x.balance; }
    function panics(uint256 x) external { many[19] = x; many[20] = 10 / (x % 4); uint256[] memory m = new uint256[](x % 7); m[x % 9] = 1; }
    function invalid(uint256 x) external { many[21] = x; if (x % 3 == 0) assembly { invalid() } }
    function innerInvalid(uint256 x) external { try this.invalid{gas: 100000}(x) {} catch { many[22]++; } }
    function statics() external { (bool ok,) = address(this).staticcall(abi.encodeCall(this.clear, (1))); many[23] = ok ? 1 : 2; }
    function gone() external { Bomb x = new Bomb(); x.boom(payable(address(this))); }
    function transient_(uint256 x) external { uint256 r; assembly { tstore(5, x) r := tload(5) } many[24] = r; }
    function transientBefore() external { uint256 r; assembly { r := tload(5) } require(r == 0); many[25]++; }
    function hashes(bytes calldata d) external { many[26] = uint256(sha256(d)) ^ uint256(uint160(ripemd160(d))) ^ uint256(keccak256(d)); (, bytes memory o) = address(5).staticcall(abi.encode(32, 32, 32, uint256(3), total, uint256(1e9 + 7))); many[27] = o.length > 0 ? abi.decode(o, (uint256)) : 0; }
    function curve(uint256 k) external { (bool ok, bytes memory o) = address(7).staticcall(abi.encode(uint256(1), uint256(2), k)); many[28] = ok ? uint256(keccak256(o)) : 1; (ok, o) = address(6).staticcall(abi.encode(uint256(1), uint256(2), uint256(1), uint256(2))); many[29] = ok ? uint256(keccak256(o)) : 1; (ok, o) = address(6).staticcall(abi.encode(k, uint256(2), uint256(1), uint256(2))); many[30] = ok ? 5 : 6; }
    function pays() external payable { many[31] += msg.value; }
    function fails(uint256 x) external { many[32] = x; emit AssertionFailed("only sometimes"); if (x % 2 == 0) revert("after the event"); }
    function deep(uint8 n) external returns (uint256) { if (n % 30 == 0) return 1; many[33] = n % 30; return 1 + this.deep(n % 30 - 1); }
    function copies(uint256 x) external { bytes memory c = address(a).code; many[34] = uint256(keccak256(c)); assembly { returndatacopy(0, 0, returndatasize()) mstore(0, x) mcopy(32, 0, 32) sstore(99, mload(32)) } }
    // hevm forgets the storage of an empty account that is touched, so not an empty one
    function storeEmpty(address x, uint256 v) external { x = address(uint160(uint256(keccak256(abi.encode(x))))); vm.deal(x, 1); vm.store(x, bytes32(uint256(7)), bytes32(v)); require(uint256(vm.load(x, bytes32(uint256(7)))) == v); many[36] = x.code.length; }
    function loadEmpty(address x) external { x = address(uint160(uint256(keccak256(abi.encode(x))))); many[37] = uint256(vm.load(x, bytes32(uint256(7)))); }
    function storeCheat(uint256 v) external { vm.store(address(vm), bytes32(uint256(7)), bytes32(v)); many[38] = address(vm).code.length; }
    function loadCheat() external { many[39] = uint256(vm.load(address(vm), bytes32(uint256(7)))); }
    // nothing touches these addresses, so hevm keeps their slots too
    function bare(uint8 k) internal pure returns (address) { return address(uint160(uint256(keccak256(abi.encode(k % 3, "bare"))))); }
    function storeBare(uint8 k, uint256 v) external { vm.store(bare(k), bytes32(uint256(7)), bytes32(v)); }
    function loadBare(uint8 k) external { many[41] = uint256(vm.load(bare(k), bytes32(uint256(7)))); }

    // hevm looks at the balance of this contract, not of x
    function prankRichCreate(address x, uint96 v) external { v %= 1000; vm.deal(address(this), v); vm.deal(x, uint256(v) + 1); vm.prank(x); try new Who{value: v}() returns (Who w) { many[40] = uint160(w.last()); } catch { many[40] = 1; } a.hit(); }

    function burn(uint256 n) external { for (uint256 i; i < n; i++) many[42] = i; }
    function rec(uint256 n) external returns (uint256) { return n == 0 ? 0 : 1 + this.rec(n - 1); }
    function recurse(uint16 n) external { many[45] = this.rec(n % 300); }
    function bottom() external { try this.endless() {} catch {} many[46]++; }
    function endless() external { this.endless(); }
    receive() external payable { many[35]++; }
}

contract Bomb { constructor() payable {} function boom(address payable to) external { selfdestruct(to); } }
