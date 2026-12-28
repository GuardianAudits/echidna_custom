// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

// Two finds, one after the other: only at step 1 climb can find something, only at step 2
// jump fails. Every second call of close ends it all, so most sequences leave a state where
// nothing works any more. The calls of look find things of their own.
contract Ladder {
    uint256 step;
    uint256 seen;
    bool closed;
    function start(uint256 x) external { if (!closed && x % 32 == 21) step = 1; }
    function climb(uint256 x) external { if (!closed && step == 1 && x % 32 == 22) step = 2; }
    function jump(uint256 x) external { if (!closed && step == 2 && x % 32 == 23) assert(false); }
    function close(uint256 x) external { if (x % 2 == 0) closed = true; }
    function look(uint256 x) external {
        if (x % 32 == 0) seen = 1;
        if (x % 32 == 1) seen = 2;
        if (x % 32 == 2) seen = 3;
        if (x % 32 == 3) seen = 4;
        if (x % 32 == 4) seen = 5;
        if (x % 32 == 5) seen = 6;
        if (x % 32 == 6) seen = 7;
        if (x % 32 == 7) seen = 8;
        if (x % 32 == 8) seen = 9;
        if (x % 32 == 9) seen = 10;
        if (x % 32 == 10) seen = 11;
        if (x % 32 == 11) seen = 12;
        if (x % 32 == 12) seen = 13;
        if (x % 32 == 13) seen = 14;
        if (x % 32 == 14) seen = 15;
        if (x % 32 == 15) seen = 16;
        if (x % 32 == 16) seen = 17;
        if (x % 32 == 17) seen = 18;
        if (x % 32 == 18) seen = 19;
        if (x % 32 == 19) seen = 20;
    }
}
