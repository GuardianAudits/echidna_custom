pragma solidity ^0.8.0;
interface Vm {
  function warp(uint256) external; function roll(uint256) external;
  function getBlockTimestamp() external view returns (uint256); function getBlockNumber() external view returns (uint256);
}
contract Reader {
  function time() external view returns (uint256) { return block.timestamp; }
  function number() external view returns (uint256) { return block.number; }
}
// A compiler may read block.timestamp again where a saved copy stands, so there and
// back again needs the cheatcode that reads it.
contract Clock {
  Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D); Reader reader = new Reader(); uint256 done;
  function time(uint32 more) external {
    uint256 t = vm.getBlockTimestamp(); assert(t == reader.time());
    vm.warp(t + more); assert(vm.getBlockTimestamp() == t + more && reader.time() == t + more);
    vm.warp(t); assert(vm.getBlockTimestamp() == t && reader.time() == t); done |= 1;
  }
  function number(uint32 more) external {
    uint256 n = vm.getBlockNumber(); assert(n == reader.number());
    vm.roll(n + more); assert(vm.getBlockNumber() == n + more && reader.number() == n + more);
    vm.roll(n); assert(vm.getBlockNumber() == n && reader.number() == n); done |= 2;
  }
  // these fail once the others came to their end
  function readTime() external { assert(done & 1 == 0); }
  function readNumber() external { assert(done & 2 == 0); }
}
