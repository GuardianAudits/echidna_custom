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

// A failure after 150 steps. Every 20 steps there is something new, so that the
// sequences that got there are kept.
contract Far {
    uint256 steps;
    uint256 reached;

    function step() external {
        steps++;
        if (steps == 20) reached = 1;
        if (steps == 40) reached = 2;
        if (steps == 60) reached = 3;
        if (steps == 80) reached = 4;
        if (steps == 100) reached = 5;
        if (steps == 120) reached = 6;
        if (steps == 140) reached = 7;
    }
    function far() external view { assert(steps < 150); }
}
