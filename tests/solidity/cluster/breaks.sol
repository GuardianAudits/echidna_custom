// A suite in the usual style: all checks go through a library contract that
// logs the reason and has one assert for all of them.
contract Checks {
  event AssertFail(string);
  event AssertEqFail(string);
  event Note(string, uint256);

  function t(bool ok, string memory reason) public {
    if (!ok) {
      emit AssertFail(reason);
      assert(false);
    }
  }

  function eq(uint256 a, uint256 b, string memory reason) public {
    if (a != b) {
      emit AssertEqFail(string(abi.encodePacked("Invalid: ", digits(a), "!=", digits(b), ", reason: ", reason)));
      assert(false);
    }
  }

  function note(uint256 x) public {
    emit Note("seen", x);
  }

  // the text of an assertion, without failing it
  function mention(string memory reason) public {
    emit AssertFail(reason);
  }

  function digits(uint256 x) internal pure returns (string memory) {
    bytes memory b = new bytes(4);
    for (uint256 i = 0; i < 4; i++) {
      b[3 - i] = bytes1(uint8(48 + x % 10));
      x /= 10;
    }
    return string(b);
  }
}

contract Breaks {
  Checks internal fl = new Checks();
  string[3] internal reasons = ["INV-01: debt", "INV-02: fees", "INV-03: gone"];
  uint256 internal counter;

  // several invariants in one handler. The calls with 1, 2 and 3 run the same
  // code and use the same gas, only the reason differs.
  function check(uint256 which) public {
    fl.note(7);
    fl.t(which > 3, reasons[which % 3]);
  }

  function compare(uint256 a) public {
    fl.eq(a % 10000, 10000, "INV-04: equal");
  }

  // two texts, the last one is what failed
  function late() public {
    fl.mention("INV-05: only mentioned");
    fl.t(false, "INV-06: failed");
  }

  function silent(uint256 x) public {
    assert(x == 0);
  }

  function always() public {
    counter += 1;
    fl.t(false, "INV-07: always");
  }

  function never(uint256 x) public {
    counter += x % 3;
    fl.t(true, "INV-08: never");
  }
}
