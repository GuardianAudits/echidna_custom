pragma solidity >=0.8.4;

// The code under test: what logical coverage should report on.
contract Target {
  error TooBig(uint256 value);

  uint256 public value;

  function setValue(uint256 v) external {
    if (v > 1000) revert TooBig(v);
    value = v;
  }

  function getValue() external view returns (uint256) {
    return value;
  }
}

// A forwarding helper like the templates' SentryFuzzLib: the harness calls
// it, and it makes the call to the code under test.
contract Forwarder {
  function doFunctionCall(address target, bytes memory callData) public returns (bool success, bytes memory returnData) {
    (success, returnData) = target.call(callData);
  }
}

// The harness. Echidna's seeds are clamped before they reach Target, so the
// values Target receives are bounded while the seeds are not.
contract ProtocolCallsTest {
  Target internal target = new Target();
  Forwarder internal fl = new Forwarder();

  // Direct call from the harness: values 0..1999, above 1000 they revert.
  function fuzz_direct(uint256 seed) public {
    (bool ok, ) = address(target).call(abi.encodeWithSelector(Target.setValue.selector, seed % 2000));
    ok;
  }

  // Through the forwarder: values 0..499, always succeed.
  function fuzz_forward(uint256 seed) public {
    fl.doFunctionCall(address(target), abi.encodeWithSelector(Target.setValue.selector, seed % 500));
  }

  // A view call: not a protocol call.
  function fuzz_view() public view returns (uint256) {
    return target.getValue();
  }

  function echidna_true() public pure returns (bool) {
    return true;
  }
}
