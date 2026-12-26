pragma solidity ^0.8.0;
interface Vm { function record() external; function accesses(address) external returns (bytes32[] memory, bytes32[] memory);
  function load(address, bytes32) external returns (bytes32); function store(address, bytes32, bytes32) external; function warp(uint256) external; }
contract Token { mapping(address => uint) public balanceOf; uint public total; uint[] list;
  function touch(uint x) external { balanceOf[msg.sender] += x; total = x; total += 1; list.push(x); if (x % 5 == 0) revert("five"); }
  function sum() external view returns (uint s) { s = total; for (uint i; i < list.length && i < 5; i++) s += list[i]; s += total; }
  function bad(uint x) external view returns (bool ok) { (ok,) = address(this).staticcall(abi.encodeCall(this.touch, (x))); } }
contract Lib { uint a; uint b; function set(uint x) external { b = a + x; a = b; } }
// every way of recording storage accesses; the answer goes to the storage, so that a difference shows
contract Record {
  Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D); Token t = new Token(); Lib l = new Lib(); uint a; uint b; bytes32 public seen; uint public n;
  event Slots(bytes32[] reads, bytes32[] writes);
  constructor() payable {}
  function keep(address who) internal { (bytes32[] memory r, bytes32[] memory w) = vm.accesses(who); seen = keccak256(abi.encode(seen, r, w)); n += r.length + 100 * w.length; emit Slots(r, w); }
  function none(uint) external { keep(address(t)); }
  function find(address u) external { vm.record(); t.balanceOf(u); keep(address(t)); }
  function writes(uint x) external { vm.record(); try t.touch(x) {} catch {} keep(address(t)); keep(address(this)); }
  function reads(uint x) external { t.touch(x | 1); vm.record(); t.sum(); keep(address(t)); vm.record(); keep(address(t)); }
  function inStatic(uint x) external { vm.record(); try t.bad(x) {} catch {} keep(address(t)); }
  function proxy(uint x) external { vm.record(); (bool ok,) = address(l).delegatecall(abi.encodeCall(Lib.set, (x % 1e9))); require(ok); keep(address(this)); keep(address(l)); }
  function own(uint x) external { vm.record(); a = x; b = a; a = 0; vm.store(address(this), bytes32(uint(77)), bytes32(x)); vm.load(address(this), bytes32(uint(78))); keep(address(this)); }
  function deal(address u, uint x) external { vm.record(); t.balanceOf(u); (bytes32[] memory r,) = vm.accesses(address(t)); for (uint i; i < r.length; i++) vm.store(address(t), r[i], bytes32(x)); assert(t.balanceOf(u) == x); }
}
