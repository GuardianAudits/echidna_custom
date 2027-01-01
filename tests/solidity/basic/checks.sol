pragma solidity ^0.8.0;
// Every check of hevm, each once so that it fails and once so that it holds. The list is made with the signatures of forge-std
contract Checks {
  string constant T = "a message"; uint public held;
  function check(string memory signature, bytes memory arguments) internal { (bool ok, bytes memory why) = 0x7109709ECfa91a80626fF3989D68f67F5b1DD12D.call(bytes.concat(bytes4(keccak256(bytes(signature))), arguments)); if (!ok) assembly { revert(add(why, 32), mload(why)) } }
  function fails0_True(uint x) external { if (x == 7) return; check("assertTrue(bool)", abi.encode(x == 7)); }
  function fails1_False(uint x) external { if (x == 7) return; check("assertFalse(bool)", abi.encode(x != 7)); }
  function fails2_Eq(uint x) external { if (x == 7) return; check("assertEq(bool,bool)", abi.encode(true, x == 7)); }
  function fails3_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bool,bool)", abi.encode(true, true)); }
  function fails4_Eq(uint x) external { if (x == 7) return; check("assertEq(uint256,uint256)", abi.encode(x, uint(7))); }
  function fails5_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(uint256,uint256)", abi.encode(x, x)); }
  function fails6_Eq(uint x) external { if (x == 7) return; check("assertEq(int256,int256)", abi.encode(int(x), int(7))); }
  function fails7_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(int256,int256)", abi.encode(int(x), int(x))); }
  function fails8_Eq(uint x) external { if (x == 7) return; check("assertEq(address,address)", abi.encode(address(uint160(x)), address(7))); }
  function fails9_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(address,address)", abi.encode(address(uint160(x)), address(uint160(x)))); }
  function fails10_Eq(uint x) external { if (x == 7) return; check("assertEq(bytes32,bytes32)", abi.encode(bytes32(x), bytes32(uint(7)))); }
  function fails11_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bytes32,bytes32)", abi.encode(bytes32(x), bytes32(x))); }
  function fails12_Eq(uint x) external { if (x == 7) return; check("assertEq(string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(7)))); }
  function fails13_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(x)))); }
  function fails14_Eq(uint x) external { if (x == 7) return; check("assertEq(bytes,bytes)", abi.encode(abi.encode(x), abi.encode(7))); }
  function fails15_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bytes,bytes)", abi.encode(abi.encode(x), abi.encode(x))); }
  function fails16_Lt(uint x) external { if (x == 7) return; check("assertLt(uint256,uint256)", abi.encode(uint(8), uint(8))); }
  function fails17_Le(uint x) external { if (x == 7) return; check("assertLe(uint256,uint256)", abi.encode(uint(9), uint(8))); }
  function fails18_Gt(uint x) external { if (x == 7) return; check("assertGt(uint256,uint256)", abi.encode(uint(8), uint(8))); }
  function fails19_Ge(uint x) external { if (x == 7) return; check("assertGe(uint256,uint256)", abi.encode(uint(7), uint(8))); }
  function fails20_ApproxEqAbs(uint x) external { if (x == 7) return; check("assertApproxEqAbs(uint256,uint256,uint256)", abi.encode(uint(1000), uint(1100), uint(1))); }
  function fails21_ApproxEqRel(uint x) external { if (x == 7) return; check("assertApproxEqRel(uint256,uint256,uint256)", abi.encode(uint(1000), uint(1100), uint(1e16))); }
  function fails22_Lt(uint x) external { if (x == 7) return; check("assertLt(int256,int256)", abi.encode(int(8), int(8))); }
  function fails23_Le(uint x) external { if (x == 7) return; check("assertLe(int256,int256)", abi.encode(int(9), int(8))); }
  function fails24_Gt(uint x) external { if (x == 7) return; check("assertGt(int256,int256)", abi.encode(int(8), int(8))); }
  function fails25_Ge(uint x) external { if (x == 7) return; check("assertGe(int256,int256)", abi.encode(int(7), int(8))); }
  function fails26_ApproxEqAbs(uint x) external { if (x == 7) return; check("assertApproxEqAbs(int256,int256,uint256)", abi.encode(int(1000), int(1100), uint(1))); }
  function fails27_ApproxEqRel(uint x) external { if (x == 7) return; check("assertApproxEqRel(int256,int256,uint256)", abi.encode(int(1000), int(1100), uint(1e16))); }
  function fails28_True(uint x) external { if (x == 7) return; check("assertTrue(bool,string)", abi.encode(x == 7, T)); }
  function fails29_False(uint x) external { if (x == 7) return; check("assertFalse(bool,string)", abi.encode(x != 7, T)); }
  function fails30_Eq(uint x) external { if (x == 7) return; check("assertEq(bool,bool,string)", abi.encode(true, x == 7, T)); }
  function fails31_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bool,bool,string)", abi.encode(true, true, T)); }
  function fails32_Eq(uint x) external { if (x == 7) return; check("assertEq(uint256,uint256,string)", abi.encode(x, uint(7), T)); }
  function fails33_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(uint256,uint256,string)", abi.encode(x, x, T)); }
  function fails34_Eq(uint x) external { if (x == 7) return; check("assertEq(int256,int256,string)", abi.encode(int(x), int(7), T)); }
  function fails35_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(int256,int256,string)", abi.encode(int(x), int(x), T)); }
  function fails36_Eq(uint x) external { if (x == 7) return; check("assertEq(address,address,string)", abi.encode(address(uint160(x)), address(7), T)); }
  function fails37_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(address,address,string)", abi.encode(address(uint160(x)), address(uint160(x)), T)); }
  function fails38_Eq(uint x) external { if (x == 7) return; check("assertEq(bytes32,bytes32,string)", abi.encode(bytes32(x), bytes32(uint(7)), T)); }
  function fails39_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bytes32,bytes32,string)", abi.encode(bytes32(x), bytes32(x), T)); }
  function fails40_Eq(uint x) external { if (x == 7) return; check("assertEq(string,string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(7)), T)); }
  function fails41_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(string,string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(x)), T)); }
  function fails42_Eq(uint x) external { if (x == 7) return; check("assertEq(bytes,bytes,string)", abi.encode(abi.encode(x), abi.encode(7), T)); }
  function fails43_NotEq(uint x) external { if (x == 7) return; check("assertNotEq(bytes,bytes,string)", abi.encode(abi.encode(x), abi.encode(x), T)); }
  function fails44_Lt(uint x) external { if (x == 7) return; check("assertLt(uint256,uint256,string)", abi.encode(uint(8), uint(8), T)); }
  function fails45_Le(uint x) external { if (x == 7) return; check("assertLe(uint256,uint256,string)", abi.encode(uint(9), uint(8), T)); }
  function fails46_Gt(uint x) external { if (x == 7) return; check("assertGt(uint256,uint256,string)", abi.encode(uint(8), uint(8), T)); }
  function fails47_Ge(uint x) external { if (x == 7) return; check("assertGe(uint256,uint256,string)", abi.encode(uint(7), uint(8), T)); }
  function fails48_ApproxEqAbs(uint x) external { if (x == 7) return; check("assertApproxEqAbs(uint256,uint256,uint256,string)", abi.encode(uint(1000), uint(1100), uint(1), T)); }
  function fails49_ApproxEqRel(uint x) external { if (x == 7) return; check("assertApproxEqRel(uint256,uint256,uint256,string)", abi.encode(uint(1000), uint(1100), uint(1e16), T)); }
  function fails50_Lt(uint x) external { if (x == 7) return; check("assertLt(int256,int256,string)", abi.encode(int(8), int(8), T)); }
  function fails51_Le(uint x) external { if (x == 7) return; check("assertLe(int256,int256,string)", abi.encode(int(9), int(8), T)); }
  function fails52_Gt(uint x) external { if (x == 7) return; check("assertGt(int256,int256,string)", abi.encode(int(8), int(8), T)); }
  function fails53_Ge(uint x) external { if (x == 7) return; check("assertGe(int256,int256,string)", abi.encode(int(7), int(8), T)); }
  function fails54_ApproxEqAbs(uint x) external { if (x == 7) return; check("assertApproxEqAbs(int256,int256,uint256,string)", abi.encode(int(1000), int(1100), uint(1), T)); }
  function fails55_ApproxEqRel(uint x) external { if (x == 7) return; check("assertApproxEqRel(int256,int256,uint256,string)", abi.encode(int(1000), int(1100), uint(1e16), T)); }
  function hold(uint x) external {
    check("assertTrue(bool)", abi.encode(true));
    check("assertFalse(bool)", abi.encode(false));
    check("assertEq(bool,bool)", abi.encode(true, true));
    check("assertNotEq(bool,bool)", abi.encode(true, false));
    check("assertEq(uint256,uint256)", abi.encode(x, x));
    check("assertNotEq(uint256,uint256)", abi.encode(uint(1), uint(2)));
    check("assertEq(int256,int256)", abi.encode(int(x), int(x)));
    check("assertNotEq(int256,int256)", abi.encode(int(1), int(-1)));
    check("assertEq(address,address)", abi.encode(address(uint160(x)), address(uint160(x))));
    check("assertNotEq(address,address)", abi.encode(address(1), address(2)));
    check("assertEq(bytes32,bytes32)", abi.encode(bytes32(x), bytes32(x)));
    check("assertNotEq(bytes32,bytes32)", abi.encode(bytes32(uint(1)), bytes32(uint(2))));
    check("assertEq(string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(x))));
    check("assertNotEq(string,string)", abi.encode("a", "b"));
    check("assertEq(bytes,bytes)", abi.encode(abi.encode(x), abi.encode(x)));
    check("assertNotEq(bytes,bytes)", abi.encode(bytes("a"), bytes("ab")));
    check("assertLt(uint256,uint256)", abi.encode(uint(7), uint(8)));
    check("assertLe(uint256,uint256)", abi.encode(uint(8), uint(8)));
    check("assertGt(uint256,uint256)", abi.encode(uint(8), uint(7)));
    check("assertGe(uint256,uint256)", abi.encode(uint(8), uint(8)));
    check("assertApproxEqAbs(uint256,uint256,uint256)", abi.encode(uint(1000), uint(1001), uint(1)));
    check("assertApproxEqRel(uint256,uint256,uint256)", abi.encode(uint(1000), uint(1001), uint(1e16)));
    check("assertLt(int256,int256)", abi.encode(int(7), int(8)));
    check("assertLe(int256,int256)", abi.encode(int(8), int(8)));
    check("assertGt(int256,int256)", abi.encode(int(8), int(7)));
    check("assertGe(int256,int256)", abi.encode(int(8), int(8)));
    check("assertApproxEqAbs(int256,int256,uint256)", abi.encode(int(1000), int(1001), uint(1)));
    check("assertApproxEqRel(int256,int256,uint256)", abi.encode(int(1000), int(1001), uint(1e16)));
    check("assertTrue(bool,string)", abi.encode(true, T));
    check("assertFalse(bool,string)", abi.encode(false, T));
    check("assertEq(bool,bool,string)", abi.encode(true, true, T));
    check("assertNotEq(bool,bool,string)", abi.encode(true, false, T));
    check("assertEq(uint256,uint256,string)", abi.encode(x, x, T));
    check("assertNotEq(uint256,uint256,string)", abi.encode(uint(1), uint(2), T));
    check("assertEq(int256,int256,string)", abi.encode(int(x), int(x), T));
    check("assertNotEq(int256,int256,string)", abi.encode(int(1), int(-1), T));
    check("assertEq(address,address,string)", abi.encode(address(uint160(x)), address(uint160(x)), T));
    check("assertNotEq(address,address,string)", abi.encode(address(1), address(2), T));
    check("assertEq(bytes32,bytes32,string)", abi.encode(bytes32(x), bytes32(x), T));
    check("assertNotEq(bytes32,bytes32,string)", abi.encode(bytes32(uint(1)), bytes32(uint(2)), T));
    check("assertEq(string,string,string)", abi.encode(string(abi.encode(x)), string(abi.encode(x)), T));
    check("assertNotEq(string,string,string)", abi.encode("a", "b", T));
    check("assertEq(bytes,bytes,string)", abi.encode(abi.encode(x), abi.encode(x), T));
    check("assertNotEq(bytes,bytes,string)", abi.encode(bytes("a"), bytes("ab"), T));
    check("assertLt(uint256,uint256,string)", abi.encode(uint(7), uint(8), T));
    check("assertLe(uint256,uint256,string)", abi.encode(uint(8), uint(8), T));
    check("assertGt(uint256,uint256,string)", abi.encode(uint(8), uint(7), T));
    check("assertGe(uint256,uint256,string)", abi.encode(uint(8), uint(8), T));
    check("assertApproxEqAbs(uint256,uint256,uint256,string)", abi.encode(uint(1000), uint(1001), uint(1), T));
    check("assertApproxEqRel(uint256,uint256,uint256,string)", abi.encode(uint(1000), uint(1001), uint(1e16), T));
    check("assertLt(int256,int256,string)", abi.encode(int(7), int(8), T));
    check("assertLe(int256,int256,string)", abi.encode(int(8), int(8), T));
    check("assertGt(int256,int256,string)", abi.encode(int(8), int(7), T));
    check("assertGe(int256,int256,string)", abi.encode(int(8), int(8), T));
    check("assertApproxEqAbs(int256,int256,uint256,string)", abi.encode(int(1000), int(1001), uint(1), T));
    check("assertApproxEqRel(int256,int256,uint256,string)", abi.encode(int(1000), int(1001), uint(1e16), T));
    held++;
  }
  function all_hold() external view { assert(held == 0); }
}
