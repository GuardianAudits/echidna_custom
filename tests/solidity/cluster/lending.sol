// A lending market whose bug needs handlers of two shards: one opens the
// position (deposit, borrow), the other one breaks it (priceDrop, liquidate).
contract Lending {
  event AssertFail(string reason);

  mapping(address => uint256) public collateral;
  mapping(address => uint256) public debt;
  address[] internal users;
  uint256 public price = 1000;

  uint256 internal noiseA;
  uint256 internal noiseB;

  function t(bool ok, string memory reason) internal {
    if (!ok) {
      emit AssertFail(reason);
      assert(false);
    }
  }

  // --- shard A ---

  function deposit(uint256 amount) public {
    amount = amount % 1000 + 1;
    if (collateral[msg.sender] == 0) users.push(msg.sender);
    collateral[msg.sender] += amount;
  }

  function borrow(uint256 amount) public {
    uint256 limit = collateral[msg.sender] * price * 75 / 100;
    require(limit > debt[msg.sender], "no borrowing power");
    debt[msg.sender] += amount % (limit - debt[msg.sender]) + 1;
  }

  function addNoiseA(uint256 x) public {
    if (x % 7 == 0) noiseA += 1;
    else if (x % 7 == 1) noiseA += 2;
    else require(x % 7 > 3, "noise");
  }

  function mixNoiseA(uint256 x, bool up) public {
    require(noiseA > 0, "nothing to mix");
    if (up) noiseA = noiseA * 3 + x % 5;
    else noiseA = noiseA / 2;
  }

  function resetNoiseA() public {
    require(noiseA > 20, "too early");
    noiseA = 0;
  }

  // --- shard B ---

  function priceDrop(uint8 percent) public {
    require(percent > 0 && percent <= 20, "at most 20%");
    price = price * (100 - percent) / 100;
  }

  function liquidate(uint256 seed) public {
    require(users.length > 0, "no users");
    address user = users[seed % users.length];
    uint256 value = collateral[user] * price;
    require(debt[user] * 100 > value * 80, "healthy");
    // the whole collateral pays the debt, and nobody covers the rest
    uint256 repaid = value < debt[user] ? value : debt[user];
    debt[user] -= repaid;
    collateral[user] = 0;
    t(debt[user] == 0, "LIQ-01: liquidation leaves bad debt");
  }

  function addNoiseB(uint256 x) public {
    if (x % 5 == 0) noiseB += 1;
    else if (x % 5 == 1) noiseB += 3;
    else require(x % 5 > 2, "noise");
  }

  function mixNoiseB(uint256 x, bool up) public {
    require(noiseB > 0, "nothing to mix");
    if (up) noiseB = noiseB * 2 + x % 3;
    else noiseB = noiseB / 3;
  }

  function resetNoiseB() public {
    require(noiseB > 30, "too early");
    noiseB = 0;
  }
}
