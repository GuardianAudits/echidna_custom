pragma solidity >=0.8.4;

contract LogicalCoverageTest {
  error ForcedRevert();

  function alwaysSucceeds() public pure returns (bool) {
    return true;
  }

  function alwaysRevertsCustom() public pure {
    revert ForcedRevert();
  }

  function alwaysRevertsRequire() public pure {
    require(false, "forced require");
  }

  function echidna_true() public pure returns (bool) {
    return true;
  }
}
