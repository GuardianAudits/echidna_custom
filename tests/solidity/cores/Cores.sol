// Small contracts for the tests of Tests/Cores.hs.
pragma solidity >=0.8.0;

// Every step opens new code, and some calls revert.
contract Steps {
    uint256 step;
    uint256 total;
    event Total(uint256 total);

    function first(uint8 x) external { require(x > 3); if (step == 0) step = 1; }
    function second(uint256 x) external { require(step >= 1); if (x % 2 == 0) step = 2; else total += x % 100; emit Total(total); }
    function third(int64 x, address who) external returns (uint256) { require(step >= 2 && who != address(0)); if (x < 0) step = 3; return total; }
    function fourth(uint16[] calldata xs) external { require(step >= 3); for (uint256 i; i < xs.length; i++) total += xs[i]; assert(total < 1000); }
}

// Two branches of one function, each new once.
contract Finds {
    uint256 seen;
    function plain(uint256 x) external { unchecked { seen += x; } }
    function branch(uint256 x) external { if (x == 7) seen = 5; if (x == 9) seen = 6; }
}

// Values that a call returns, tells in an event, and the address of a contract it makes.
contract Tells {
    event Told(uint256 value);
    function tell(uint256 x) external returns (uint256) { unchecked { emit Told(x + 1111111111); return x + 2222222222; } }
    function make(uint256) external { new Finds(); }
    function take(uint256 x, address who) external {}
}

// Three failures, each for one thing that a medusish worker does. The budget
// for them is in the test. Neither is to be changed because the test fails.
contract Outcome {
    // 1. The last value that a call of this sequence returned. The time of the
    // calls and their number make it another one in each sequence.
    uint256 secret;
    function draw(uint256 salt) external returns (uint256) {
        secret = uint256(keccak256(abi.encode(secret, salt, block.timestamp, block.number)));
        return secret;
    }
    function guess(uint256 x) external { assert(secret == 0 || x != secret); }

    // 2. The sum of two constants, in a type that neither fits in.
    uint256 constant A = 0x3b7e151628aed2a6abf7158809cf4f3c762e7160f38b4da56a784d9045190cfe;
    uint256 constant B = 0x243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89;
    function narrow(uint64 x) external { unchecked { assert(x != uint64(A + B)); } }

    // 3. Twelve steps in this order, each with code of its own.
    uint256 height;
    function rung1() external { require(height == 0); height = 1; }
    function rung2() external { require(height == 1); height = 2; }
    function rung3() external { require(height == 2); height = 3; }
    function rung4() external { require(height == 3); height = 4; }
    function rung5() external { require(height == 4); height = 5; }
    function rung6() external { require(height == 5); height = 6; }
    function rung7() external { require(height == 6); height = 7; }
    function rung8() external { require(height == 7); height = 8; }
    function rung9() external { require(height == 8); height = 9; }
    function rung10() external { require(height == 9); height = 10; }
    function rung11() external { require(height == 10); height = 11; }
    function rung12() external { require(height == 11); height = 12; }
    function top() external { assert(height < 12); }
}
