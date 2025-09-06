# 📚 Bookmint - Book NFT Publishing Protocol

> Token-gated full-book access through NFT ownership 🔐

## 🌟 Overview

Bookmint is a decentralized book publishing protocol built on Stacks blockchain that enables authors and publishers to mint books as NFTs, providing token-gated access to full book content. Readers purchase book NFTs to gain exclusive access to the complete digital content.

## ✨ Features

- 📖 **Publish Books as NFTs** - Authors can publish books with metadata and content hashes
- 💰 **Mint & Purchase** - Readers buy book NFTs to access full content
- 🔒 **Token-Gated Access** - Only NFT owners can access book content
- 💸 **Royalty System** - Publishers earn royalties on each sale
- ⭐ **Review System** - NFT owners can rate and review books
- 🔄 **Transfer Books** - NFT owners can transfer their book access
- 💼 **Publisher Dashboard** - Track earnings and manage book prices

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

```bash
git clone <your-repo>
cd bookmint
clarinet check
```

## 📋 Usage

### For Publishers/Authors

#### 1. Publish a Book
```clarity
(contract-call? .Bookmint publish-book 
  "The Great Adventure" 
  "John Doe" 
  u1000000 
  "abc123hash..." 
  "https://metadata.uri" 
  u100 
  u500)
```

#### 2. Update Book Price
```clarity
(contract-call? .Bookmint update-book-price u1 u1500000)
```

### For Readers

#### 1. Purchase/Mint a Book
```clarity
(contract-call? .Bookmint mint-book u1)
```

#### 2. Access Book Content
```clarity
(contract-call? .Bookmint get-book-content u1)
```

#### 3. Add a Review
```clarity
(contract-call? .Bookmint add-review u1 u5 "Amazing book!")
```

#### 4. Transfer Book Access
```clarity
(contract-call? .Bookmint transfer-book u1 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

### Read-Only Functions

#### Check Book Information
```clarity
(contract-call? .Bookmint get-book-info u1)
```

#### Verify Access
```clarity
(contract-call? .Bookmint has-book-access u1 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

#### Get Publisher Earnings
```clarity
(contract-call? .Bookmint get-publisher-earnings 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

## 🏗️ Contract Structure

### Data Maps
- `books` - Store book metadata and publishing info
- `book-owners` - Track NFT ownership and purchase history
- `publisher-earnings` - Track publisher revenue
- `book-reviews` - Store user reviews and ratings

### Key Functions
- `publish-book` - Create new book NFT collection
- `mint-book` - Purchase book NFT and gain access
- `get-book-content` - Access full book content (token-gated)
- `transfer-book` - Transfer book ownership
- `add-review` - Rate and review books

## 💡 Business Model

- **Platform Fee**: 2.5% on each book sale
- **Publisher Royalties**: Customizable percentage per book
- **Secondary Sales**: Royalties on transfers

## 🔧 Testing

```bash
clarinet test
```

## 🤝 Contributing

1. Fork the repository
2. Create feature branch (`git checkout -b feature/amazing-feature`)
3. Commit changes (`git commit -m 'Add amazing feature'`)
4. Push to branch (`git push origin feature/amazing-feature`)
5. Open Pull Request

## 📄 License

This project is licensed under the MIT License.

## 🎯 Roadmap

- [ ] Multi-format support (PDF, EPUB, etc.)
- [ ] Subscription model for publishers
- [ ] Advanced royalty splitting
- [ ] Book lending mechanism
- [ ] Integration with IPFS for content storage
- [ ] Mobile app for reading


