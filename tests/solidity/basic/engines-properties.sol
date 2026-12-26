pragma solidity ^0.8.0;
interface Vm { function warp(uint256) external; function addr(uint256) external returns (address); }
contract Box { uint public v; function set(uint x) external { v = x; } }
// Property tests that write, move the time, revert and use up their gas: none of that may stay
contract Props {
  Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D);
  uint public a; uint public asked; uint last; Box box = new Box(); Box[] boxes; event E(uint);
  function add(uint8 x) external { a += x; assert(asked == 0 && box.v() == 0); }
  function wait_(uint8 x) external { last = block.timestamp; a ^= x; if (x == 7) revert("seven"); }
  function reset() external { a = 0; }
  function echidna_writes() external returns (bool) { bool was = asked == 0 && box.v() == 0 && boxes.length == 0; asked++; box.set(a + 1); boxes.push(new Box()); vm.warp(block.timestamp + 1 days); emit E(a); return was; }
  function echidna_time() external view returns (bool) { return block.timestamp >= last; }
  function echidna_revert_always() external returns (bool) { asked++; revert("on purpose"); }
  function echidna_gas() external returns (bool) { if (a % 5 == 3) { try this.burn{gas: 50000}() {} catch {} } return asked == 0; }
  function burn() external { require(msg.sender == address(this)); while (true) asked++; }
  function echidna_small() external view returns (bool) { return a < 600; }
}
