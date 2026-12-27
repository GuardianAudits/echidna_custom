// Inner calls that stop in the middle of a block of code, in every way there
// is. Both engines must mark and count the same instructions: all up to the
// one that fails, and that one too.
contract Victim {
    uint256 public n;

    event Done(uint256 n);

    constructor() {
        for (uint256 i; i < 20; i++) n += i;
    }

    // until the gas is gone
    function burn() external pure {
        uint256 x;
        while (true) x = uint256(keccak256(abi.encode(x)));
    }

    // with little gas it stops anywhere; in a static call at the first write, or at the event
    function work(uint8 rounds) external {
        for (uint256 i; i < rounds; i++) n += i;
        emit Done(n);
    }

    function invalid() external pure {
        assembly {
            invalid()
        }
    }
}

contract Stops {
    uint256 stopped;
    Victim victim = new Victim();
    // JUMPDEST, PUSH1 1, POP, and then: a POP from an empty stack; a byte that
    // is no instruction, in the middle of a block; a jump to nowhere
    address[3] raws = [raw(hex"5b600150505b00"), raw(hex"5b6001500c600150"), raw(hex"5b600150604056")];

    // A contract with this code.
    function raw(bytes memory code) internal returns (address at) {
        bytes memory creation = abi.encodePacked(hex"61", uint16(code.length), hex"80600c6000396000f3", code);
        assembly {
            at := create(0, add(creation, 32), mload(creation))
        }
    }

    function burn(uint16 gas) public {
        try victim.burn{gas: gas}() {} catch { stopped += 1; }
    }

    function work(uint16 gas, uint8 rounds) public {
        try victim.work{gas: gas}(rounds) {} catch { stopped += 1; }
    }

    // it finishes first and then stops half way, at the same depth in one call
    function again(uint16 gas, uint8 rounds) public {
        victim.work(rounds);
        work(gas, rounds);
    }

    // one call deeper
    function deeper(uint16 gas, uint8 rounds) public {
        this.work(gas, rounds);
    }

    // in a call that reverts as a whole
    function reverted(uint16 gas, uint8 rounds) public {
        work(gas, rounds);
        revert("all of it");
    }

    function inStatic(uint8 rounds) public {
        (bool ok,) = address(victim).staticcall(abi.encodeCall(Victim.work, (rounds)));
        if (!ok) stopped += 1;
    }

    function invalid() public {
        try victim.invalid() {} catch { stopped += 1; }
    }

    function rawCode(uint8 which) public {
        (bool ok,) = raws[which % 3].call("");
        if (!ok) stopped += 1;
    }

    // a creation that runs out of gas: in the constructor, or when its code is stored
    function creation(uint24 gas) public {
        try this.make{gas: gas % 400000}() {} catch { stopped += 1; }
    }

    function make() external {
        new Victim();
    }
}
