// The inner call runs until its gas is gone, somewhere inside a block.
contract Burner {
    function burn() external pure {
        uint256 x;
        while (true) x = uint256(keccak256(abi.encode(x)));
    }
}

contract CountsGas {
    uint256 stopped;
    Burner burner = new Burner();

    function burn(uint16 gas) public {
        try burner.burn{gas: gas}() {} catch { stopped += 1; }
    }

    function other(uint8 n) public {
        for (uint256 i; i < n; i++) stopped += i;
    }
}
