pragma solidity ^0.8.0;

contract Pays {
    struct Order { uint8 id; }
    function paysOrder(Order calldata) external payable {}
    function pays(uint8) external payable {}
    function free(uint8) external {}
}
