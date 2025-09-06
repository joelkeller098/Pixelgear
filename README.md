# 🎮 Pixelgear - Interoperable Gaming NFTs

## 🚀 Overview

Pixelgear is a Clarity smart contract that enables the creation, trading, and management of in-game assets as NFTs on the Stacks blockchain. Each NFT represents a unique piece of gaming equipment with customizable stats, rarity levels, and full marketplace functionality.

## ✨ Features

- 🎯 **Mint Gaming Assets**: Create unique gear with custom stats (attack, defense, durability, level)
- 🏪 **Built-in Marketplace**: List, buy, and sell gear directly through the contract
- 📊 **Game Statistics**: Each item has RPG-style stats for game integration
- 🎨 **Rarity System**: Support for different rarity tiers
- 👜 **Inventory Management**: Track user collections automatically
- ⬆️ **Upgradeable Stats**: Owners can enhance their gear over time
- 🔄 **Full Interoperability**: Standard NFT trait implementation for cross-platform use

## 🛠️ Core Functions

### Minting
```clarity
(mint-gear recipient name description image rarity attack defense durability level)
```

### Trading
```clarity
(list-for-sale token-id price)
(buy-gear token-id)
(transfer token-id sender recipient)
```

### Upgrading
```clarity
(upgrade-gear token-id new-attack new-defense new-durability new-level)
```

## 📖 Read-Only Functions

- `get-token-metadata` - Get complete item information
- `get-gear-stats` - Retrieve game statistics
- `get-user-inventory` - View user's collection
- `get-market-listing` - Check marketplace listings
- `is-gear-for-sale` - Verify if item is listed

## 🎯 Use Cases

- 🎮 **Game Integration**: Import/export items between different games
- 💰 **Asset Trading**: Create secondary markets for gaming items
- 🏆 **Achievement Systems**: Mint rare rewards for game accomplishments
- 🎲 **Loot Systems**: Generate random gear with varying stats
- 🤝 **Cross-Game Economy**: Enable shared economies across gaming platforms

## 🚀 Getting Started

1. Deploy the contract to Stacks blockchain
2. Mint your first gaming assets using `mint-gear`
3. Players can trade items through the built-in marketplace
4. Integrate with your game using the read-only functions
5. Enable stat upgrades for player progression

## 🔧 Integration Example

```javascript
// Get player's gear stats for game logic
const gearStats = await callReadOnlyFunction({
  contractAddress: 'ST1234...',
  contractName: 'pixelgear',
  functionName: 'get-gear-stats',
  functionArgs: [uintCV(tokenId)]
});
```

## 🎨 Metadata Structure

Each Pixelgear NFT contains:
- **Basic Info**: Name, description, image URL
- **Rarity**: Common, Rare, Epic, Legendary, etc.
- **Game Stats**: Attack, Defense, Durability, Level
- **Marketplace Data**: Pricing and availability

## 🌟 Why Pixelgear?

Transform your gaming ecosystem with true asset ownership, cross-game compatibility, and player-driven economies. Pixelgear makes it simple to implement blockchain-based gaming items that players actually own and can trade freely.

Ready to revolutionize gaming? Deploy Pixelgear today! 🚀


