pragma solidity ^0.8.0;
interface Vm {
  function assume(bool) external; function assertTrue(bool) external; function assertFalse(bool) external;
  function assertEq(bool, bool) external; function assertEq(uint, uint) external; function assertEq(int, int) external; function assertEq(address, address) external; function assertEq(bytes32, bytes32) external;
  function assertNotEq(bool, bool) external; function assertNotEq(uint, uint) external; function assertNotEq(int, int) external; function assertNotEq(address, address) external; function assertNotEq(bytes32, bytes32) external;
  function assertLt(uint, uint) external; function assertLt(int, int) external; function assertLe(uint, uint) external; function assertLe(int, int) external;
  function assertGt(uint, uint) external; function assertGt(int, int) external; function assertGe(uint, uint) external; function assertGe(int, int) external;
  function assertApproxEqAbs(uint, uint, uint) external; function assertApproxEqAbs(int, int, uint) external;
}
// Each check of the cheatcodes, with values for which it holds and others for which it does not
contract Asserts {
  Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D); uint public n;
  function flags(bool a, bool b) external { n++; vm.assume(a || b); vm.assertTrue(a || b); vm.assertFalse(a && b); vm.assertNotEq(a, b); n++; }
  function equal(uint x, bool b) external { vm.assertEq(b, b); vm.assertEq(x, x); vm.assertEq(int(x), int(x)); vm.assertEq(bytes32(x), bytes32(x)); vm.assertEq(address(uint160(x)), address(uint160(x))); n++; }
  function eq(uint8 x, uint8 y) external { n++; vm.assertEq(uint(x % 4), uint(y % 4)); n++; }
  function unequal(uint x, uint y) external { vm.assertNotEq(x, y); vm.assertNotEq(int(x), int(y)); vm.assertNotEq(bytes32(x), bytes32(y)); vm.assertNotEq(address(uint160(x)), address(uint160(y))); n++; }
  function less(uint x, uint y) external { vm.assertLe(x, y); n++; vm.assertLt(x, y); vm.assertGe(y, x); vm.assertGt(y, x); n++; }
  function lessSigned(int x, int y) external { vm.assertLe(x, y); n++; vm.assertLt(x, y); vm.assertGe(y, x); vm.assertGt(y, x); n++; }
  function near(uint x, uint y, uint d) external { vm.assertApproxEqAbs(x, y, d); n++; }
  function nearSigned(int x, int y, uint d) external { vm.assertApproxEqAbs(x, y, d); n++; }
  function raw(uint8 which, uint a, uint b, uint8 cut) external {
    bytes4[6] memory s = [bytes4(keccak256("assertEq(bool,bool)")), bytes4(keccak256("assertNotEq(bool,bool)")), bytes4(keccak256("assertTrue(bool)")), bytes4(keccak256("assertNotEq(address,address)")), bytes4(keccak256("assertEq(address,address)")), bytes4(keccak256("assume(bool)"))];
    bytes memory data = abi.encodePacked(s[which % 6], a, b); uint len = cut % 3 == 0 ? data.length : cut % 3 == 1 ? 36 : cut % 69; assembly { mstore(data, len) }
    (bool ok,) = address(vm).call(data); n += ok ? 1 : 1000;
  }
}
