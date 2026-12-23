// a handler whose arguments are structs
contract Structs {
  struct Terms { uint256 amount; uint256[] parts; }
  struct Side { bool open; address owner; }

  uint256 internal seen;

  function order(uint256 seed, Terms memory terms, Side[] memory sides) public {
    seen = seed + terms.amount + sides.length;
  }
}
