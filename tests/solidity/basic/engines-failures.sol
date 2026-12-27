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
    // hevm stops here after keep(), and with it the worker
    function boom() external {
        if (left != 0) assembly { returndatacopy(0, 1000, 1) }
        emit AssertionFailed("only evm2 gets here");
    }
}
