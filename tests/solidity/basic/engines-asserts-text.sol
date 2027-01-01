pragma solidity ^0.8.0;
interface Vm {
  function assume(bool) external; function assertTrue(bool, string calldata) external; function assertFalse(bool, string calldata) external;
  function assertEq(bool, bool, string calldata) external; function assertEq(uint, uint, string calldata) external; function assertEq(int, int, string calldata) external; function assertEq(address, address, string calldata) external; function assertEq(bytes32, bytes32, string calldata) external;
  function assertNotEq(bool, bool, string calldata) external; function assertNotEq(uint, uint, string calldata) external; function assertNotEq(int, int, string calldata) external; function assertNotEq(address, address, string calldata) external; function assertNotEq(bytes32, bytes32, string calldata) external;
  function assertLt(uint, uint, string calldata) external; function assertLt(int, int, string calldata) external;
  function assertLe(uint, uint, string calldata) external; function assertLe(int, int, string calldata) external;
  function assertGt(uint, uint, string calldata) external; function assertGt(int, int, string calldata) external;
  function assertGe(uint, uint, string calldata) external; function assertGe(int, int, string calldata) external;
  function assertApproxEqAbs(uint, uint, uint, string calldata) external; function assertApproxEqAbs(int, int, uint, string calldata) external;
  function assertApproxEqRel(uint, uint, uint, string calldata) external; function assertApproxEqRel(int, int, uint, string calldata) external;
  function assertApproxEqRel(uint, uint, uint) external; function assertApproxEqRel(int, int, uint) external;
  function assertEq(string calldata, string calldata, string calldata) external; function assertNotEq(string calldata, string calldata, string calldata) external;
  function assertEq(bytes calldata, bytes calldata, string calldata) external; function assertNotEq(bytes calldata, bytes calldata, string calldata) external;
  function assertEq(bytes calldata, bytes calldata) external; function assertNotEq(bytes calldata, bytes calldata) external;
}
// The checks of engines-asserts.sol with a message, the ones with a share, and comparisons of bytes
contract AssertsWithText {
  Vm constant vm = Vm(0x7109709ECfa91a80626fF3989D68f67F5b1DD12D); uint public n;
  string constant T = "a message that is longer than one word of thirty-two bytes";
  function flags(bool a, bool b) external { n++; vm.assertTrue(a || b, T); vm.assertFalse(a && b, ""); vm.assertNotEq(a, b, T); n++; }
  function equal(uint x, bool b, string calldata t) external { vm.assertEq(b, b, t); vm.assertEq(x, x, t); vm.assertEq(int(x), int(x), t); vm.assertEq(bytes32(x), bytes32(x), t); vm.assertEq(address(uint160(x)), address(uint160(x)), t); n++; }
  function eq(uint8 x, uint8 y) external { n++; vm.assertEq(uint(x % 4), uint(y % 4), T); n++; }
  function unequal(uint x, uint y) external { vm.assertNotEq(x, y, T); vm.assertNotEq(int(x), int(y), T); vm.assertNotEq(bytes32(x), bytes32(y), T); vm.assertNotEq(address(uint160(x)), address(uint160(y)), T); n++; }
  function less(uint x, uint y) external { vm.assertLe(x, y, T); n++; vm.assertLt(x, y, T); vm.assertGe(y, x, T); vm.assertGt(y, x, T); n++; }
  function lessSigned(int x, int y) external { vm.assertLe(x, y, T); n++; vm.assertLt(x, y, T); vm.assertGe(y, x, T); vm.assertGt(y, x, T); n++; }
  function near(uint x, uint y, uint d) external { vm.assertApproxEqAbs(x, y, d, T); n++; }
  function nearSigned(int x, int y, uint d) external { vm.assertApproxEqAbs(x, y, d, T); n++; }
  function share(uint x, uint y, uint d) external { vm.assertApproxEqRel(x, y, d); n++; vm.assertApproxEqRel(x, y, d, T); n++; }
  function shareSigned(int x, int y, uint d) external { vm.assertApproxEqRel(x, y, d); n++; vm.assertApproxEqRel(x, y, d, T); n++; }
  // values around the limit: y and a little more, with about that share allowed
  function shareClose(uint128 y, uint64 more, uint8 d, bool below) external {
    uint most = y == 0 ? d : uint(more) * 1e18 / y + d % 3; if (d % 3 == 0 && most > 0) most--;
    uint x = below && more <= y ? y - more : uint(y) + more;
    vm.assertApproxEqRel(x, y, most, T); n++; vm.assertApproxEqRel(-int(x), -int(uint(y)), most, T); n++;
  }
  function shareOpposite(uint64 x, uint64 y, uint d) external { vm.assertApproxEqRel(int(uint(x)), -int(uint(y)), d % 9e18, T); n++; }
  function shareExtremes(uint8 which, uint d) external {
    int[4] memory v = [type(int).min, type(int).max, int(0), int(-1)]; vm.assertApproxEqRel(v[which % 4], v[which / 4 % 4], d, T); n++;
  }
  function texts(uint8 x, uint8 y) external {
    bytes memory a = new bytes(x % 40); bytes memory b = new bytes(y % 40); n++;
    vm.assertEq(a, a); vm.assertEq(a, a, T); vm.assertEq(string(a), string(a), T);
    if (x % 2 == 0) { vm.assertEq(a, b); } else if (y % 2 == 0) { vm.assertEq(string(a), string(b), T); } else { vm.assertEq(a, b, T); }
    n++;
  }
  function otherTexts(uint8 x, uint8 y) external {
    bytes memory a = new bytes(x % 4); bytes memory b = new bytes(y % 4); n++;
    if (x % 2 == 0) { vm.assertNotEq(a, b); } else if (y % 2 == 0) { vm.assertNotEq(string(a), string(b), T); } else { vm.assertNotEq(a, b, T); }
    n++;
  }
  // arguments that no compiler writes: cut off, or a message that does not lie where it should
  function raw(uint8 which, uint a, uint b, uint8 cut) external {
    bytes4[5] memory s = [bytes4(keccak256("assertEq(bool,bool,string)")), bytes4(keccak256("assertNotEq(address,address,string)")), bytes4(keccak256("assertTrue(bool,string)")), bytes4(keccak256("assertLt(int256,int256,string)")), bytes4(keccak256("assertEq(uint256,uint256,string)"))];
    bytes memory data = abi.encodePacked(s[which % 5], a, b, b); uint len = cut % 3 == 0 ? data.length : cut % 101; assembly { mstore(data, len) }
    (bool ok,) = address(vm).call(data); n += ok ? 1 : 1000;
  }
}
