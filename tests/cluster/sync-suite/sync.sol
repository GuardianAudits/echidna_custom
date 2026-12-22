// Each version of this suite is a commit in a test of --cluster-sync.
contract Sync {
  event AssertFail(string);
  uint256 internal version = 1;
  uint256 internal calls;

  string internal constant A_01 = "A-01: alpha";

  function check(bool ok, string memory reason) internal {
    if (!ok) {
      emit AssertFail(reason);
      assert(false);
    }
  }

  function alpha(uint256 x) public {
    bool ok = x % 2 == 1;
    check(ok, A_01);
    calls += 1;
  }

  function beta(uint256 x) public {
    check(x % 2 == 1, "B-01: beta");
    calls += 2;
  }

  function gamma(uint256 x) public {
    check(x % 2 == 1, "C-01: gamma");
    calls += 3;
  }
}
