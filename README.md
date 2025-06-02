# 🎭 RepCard - On-Chain Reputation NFTs

RepCard is a decentralized reputation system that allows users to build and maintain portable on-chain reputations through NFTs.

## 🌟 Features

- Mint reputation NFTs with customizable metadata
- Update reputation scores
- Track reputation statistics per user
- Transfer reputation cards between users
- View detailed token metadata and reputation stats

## 🛠 Technical Details

The RepCard smart contract implements the following core functionalities:

- NFT minting with reputation scores
- Reputation score updates
- Reputation statistics tracking
- Token transfers
- Metadata management

## 📚 Usage

### Minting a RepCard

```clarity
(contract-call? .rep-card mint
    recipient
    "Professional Developer"
    "Full-stack developer with 5 years experience"
    "https://example.com/image.png"
    u85
)
```

### Updating a Score

```clarity
(contract-call? .rep-card update-score token-id u90)
```

### Viewing Reputation Stats

```clarity
(contract-call? .rep-card get-reputation-stats user-principal)
```

## 🔐 Security

- Only contract owner can mint new cards and update scores
- Score values are limited to 0-99
- Built-in protection against unauthorized transfers

## 🤝 Contributing

Feel free to submit issues and enhancement requests!



