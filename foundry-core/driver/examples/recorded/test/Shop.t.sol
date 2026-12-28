// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {Shop} from "../src/Shop.sol";

contract ShopTest {
    Shop shop;

    function setUp() public { shop = new Shop(); }
    function targetContracts() external view returns (address[] memory list) {
        list = new address[](1);
        list[0] = address(shop);
    }
    function targetSenders() external pure returns (address[] memory list) {
        list = new address[](3);
        (list[0], list[1], list[2]) = (address(0x10000), address(0x20000), address(0x30000));
    }
    function invariant_nothing() external {}
}
