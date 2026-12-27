// SPDX-License-Identifier: MIT
pragma solidity ^0.8.25;

// Asks a precompile and compares the answer with the known one.
contract Precompiles {
    // what the last call cost
    uint256 used;
    // calls that came to their end
    uint256 finished;

    function ask(address precompile, uint256 gasGiven, bytes calldata input, bool works, bytes calldata output, uint256 cost) external {
        // what stands here must be gone after a call that returns nothing
        (bool same, ) = address(4).staticcall(hex"0102");
        assert(same && returnBytes().length == 2);
        (bool success, uint256 taken) = measure(precompile, gasGiven, input);
        used = taken;
        bytes memory answer = returnBytes();
        assert(success == works);
        assert(keccak256(answer) == keccak256(output));
        // the call itself takes 100, and a few instructions beside it
        assert(taken >= cost + 100 && taken < cost + 150);
        finished++;
    }

    function measure(address precompile, uint256 gasGiven, bytes memory data) internal view returns (bool success, uint256 taken) {
        assembly {
            let before := gas()
            success := staticcall(gasGiven, precompile, add(data, 32), mload(data), 0, 0)
            taken := sub(before, gas())
        }
    }

    // The output goes into memory only as far as there is some.
    function askShort(address precompile, bytes calldata input) external {
        bytes memory data = input;
        bool success;
        uint256 size;
        uint256 behind;
        assembly {
            let place := mload(0x40)
            mstore(add(place, 256), 7)
            success := staticcall(gas(), precompile, add(data, 32), mload(data), place, 288)
            size := returndatasize()
            behind := mload(add(place, 256))
        }
        assert(success && size <= 256 && behind == 7);
        finished++;
    }

    // No call before this one reverted.
    function all_finished(uint256 calls) external view {
        assert(finished == calls);
    }

    function returnBytes() internal pure returns (bytes memory answer) {
        assembly {
            answer := mload(0x40)
            mstore(answer, returndatasize())
            returndatacopy(add(answer, 32), 0, returndatasize())
            mstore(0x40, add(add(answer, 64), returndatasize()))
        }
    }
}
