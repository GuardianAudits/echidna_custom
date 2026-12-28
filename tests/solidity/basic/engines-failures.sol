// Failures that both engines see, and failures that only one of them sees.
// hevm keeps the return data of the call before a precompile call that runs out of gas, evm2 has none.
pragma solidity ^0.8.24;

contract Failures {
    event AssertionFailed(string);
    uint256 public n;
    uint256 public left = 1;

    function stale() internal view returns (uint256 r) {
        (bool first,) = address(4).staticcall(abi.encode(uint256(1)));
        (bool second,) = address(2).staticcall{gas: 1}(abi.encode(uint256(1)));
        assembly { r := returndatasize() }
        require(first && !second);
    }
    function real(uint256 x) external { n = x; if (x % 5 == 3) emit AssertionFailed("real"); }
    function realRevert(uint256 x) external { n = x; if (x % 5 == 2) { emit AssertionFailed("real, then revert"); revert("r"); } }
    function evm2Only() external { n++; if (stale() == 0) emit AssertionFailed("only evm2 sees this"); }
    function hevmOnly() external { n++; if (stale() != 0) emit AssertionFailed("only hevm sees this"); }
    function keep() external { left = stale(); }

    // property mode: false in the state evm2 makes, true in hevm's
    function echidna_left() external view returns (bool) { return left != 0; }
    // the state is the same in both, only the answer is not
    function echidna_asks() external view returns (bool) { return n != 6 || stale() != 0; }
    function echidna_real() external view returns (bool) { return n % 7 != 5; }
}

contract Stops is Failures {
    // hevm stops here after keep()
    function boom() external {
        if (left > 1) assembly { returndatacopy(0, 1000, 1) }
        emit AssertionFailed("only evm2 gets here");
    }
    // a failure in both, for another reason
    function both() external { emit AssertionFailed(stale() == 0 ? "reason in evm2" : "reason in hevm"); }
    // two failures that only evm2 sees
    function twice() external { n++; if (stale() == 0) emit AssertionFailed(n == 1 ? "the first" : "the second"); }
    // false in hevm only
    function echidna_zero() external view returns (bool) { return n != 4 || stale() == 0; }
}

// Fails in both after step(), in evm2 without it too: the shortest sequence of evm2 is none for hevm.
contract Shorter is Failures {
    bool stepped;
    function step() external { stepped = true; }
    function after_(uint256) external { if (stale() == 0 || stepped) emit AssertionFailed("after step"); }
}

// The same test fails in evm2 only with 1, and in both with 2.
contract Twice is Failures {
    function some(uint256 x) external { if ((x == 1 && stale() == 0) || x == 2) emit AssertionFailed("some"); }
}

// Before any call: evm2 has another answer than hevm to the first one, both have the same to the second.
contract FromStart is Failures {
    function echidna_start() external view returns (bool) { return stale() != 0; }
    function echidna_never() external pure returns (bool) { return false; }
}

// Before any call: 9 in evm2 and 5 in hevm, 7 in both, and one that only gets better in hevm.
contract BestFromStart is Failures {
    function echidna_opt_start() external view returns (int256) { return stale() == 0 ? int256(9) : int256(5); }
    function echidna_opt_same() external pure returns (int256) { return 7; }
    function echidna_opt_more() external view returns (int256) { return stale() == 0 ? int256(0) : int256(n); }
}
