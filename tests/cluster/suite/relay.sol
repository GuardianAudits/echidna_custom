// A bug at the end of a chain: each shard can do one step only.
contract Relay {
  uint256 internal stage;

  function first(uint256 x) public {
    require(stage == 0 && x % 4 == 1, "not first");
    stage = 1;
  }

  function second(uint256 x) public {
    require(stage == 1 && x % 4 == 2, "not second");
    stage = 2;
  }

  event AssertFail(string);

  // for isolated runs
  function loud(uint256 x) public {
    if (x % 2 == 0) {
      emit AssertFail(x % 4 == 0 ? "R-01: four" : "R-02: two");
      assert(false);
    }
  }

  function fire() public {
    require(stage == 2, "not ready");
    emit AssertFail("R-03: fired");
    assert(false);
  }
}
