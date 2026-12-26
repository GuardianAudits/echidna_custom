pragma solidity ^0.8.0;
// Both engines on every call, with a gas price. A balance that only one engine
// pays shows up in storage with the next call that reads it.
contract Other { uint public a; function set(uint x) external payable { a = x; } }
contract GasPrice {
    uint256 public seen; uint256 public bal; mapping(uint256 => uint256) m; Other o;
    constructor() payable { o = new Other(); for (uint256 i; i < 8; i++) m[i] = 1; }
    function price() external { seen = tx.gasprice; }
    function basefee() external { seen = block.basefee; }
    function senderBalance() external { bal = msg.sender.balance; }
    function originBalance() external { bal = tx.origin.balance; }
    function coinbaseBalance() external { bal = block.coinbase.balance; }
    function ownBalance() external { bal = address(this).balance; }
    function clearSlot(uint256 k) external { m[k % 16] = 0; }   // refund, if it held a value
    function setSlot(uint256 k) external { m[k % 16] = 1; }
    function setClear() external { m[99] = 1; m[99] = 0; }      // refund inside one call
    function pay() external payable {}                           // value and price together
    function payOn() external payable { o.set{value: msg.value}(1); }
    function reverts() external { m[1] = 5; revert("no"); }
    function toSender() external { payable(msg.sender).transfer(1); }
    function create_() external { new Other(); }
    function nothing() external {}
}
