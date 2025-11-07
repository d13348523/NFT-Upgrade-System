# 🎮 NFT Upgrade System

Level up your NFTs through training and experience! 🚀

## 📖 Overview

The NFT Upgrade System is a Clarity smart contract that allows users to mint upgradeable NFTs and progressively level them up through various training methods. Each NFT starts at level 1 and can be upgraded up to level 50 by gaining experience and paying upgrade costs.

## ✨ Features

- 🎯 **Mint Upgradeable NFTs**: Create unique NFTs with custom names and descriptions
- 📈 **Experience System**: Gain experience through different training methods
- ⬆️ **Level Up Mechanism**: Upgrade your NFTs when you have enough experience
- 🥋 **Multiple Training Types**: Battle, meditation, and quest training options
- 💪 **Bulk Training**: Train multiple sessions at once for efficiency
- 📊 **Stats Tracking**: View detailed statistics for each NFT

## 🎯 Core Mechanics

### Training Methods
- **Battle Training** 🗡️: 0.5 STX → 25 EXP
- **Meditation Training** 🧘: 0.3 STX → 15 EXP  
- **Quest Training** 🗺️: 0.8 STX → 40 EXP

### Level Up System
- Each level requires `level × 100` experience points
- Upgrade costs increase with level (1-10 STX range)
- Maximum level: 50

## 🚀 Getting Started

### Prerequisites
- Clarinet installed
- Stacks wallet with STX tokens

### Installation

```bash
clarinet new nft-upgrade-project

