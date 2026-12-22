// The shortest bug that needs two shards: one can only prepare, the other one
// can only fire.
contract Handoff {
  uint256 internal stage;

  function first() public {
    require(stage == 0, "done");
    stage = 1;
  }

  function second() public {
    require(stage == 1, "not yet");
    stage = 2;
  }

  function fire() public {
    require(stage == 2, "not ready");
    assert(false);
  }
}
