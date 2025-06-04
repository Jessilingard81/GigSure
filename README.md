# 🛡️ GigSure - Gig Worker Insurance DAO

> **Pooled coverage for freelancers, by freelancers** 💪

GigSure is a decentralized autonomous organization (DAO) that provides insurance coverage for gig workers through community-pooled funds. Members contribute to a shared pool and vote on claims to ensure fair and transparent coverage.

## 🌟 Features

- **🤝 Community-Driven**: Members vote on claims using voting power based on contributions
- **🏥 Multiple Coverage Types**: Health, Equipment, and Liability coverage options
- **💰 Transparent Pool**: All funds are managed on-chain with full transparency
- **⚖️ Democratic Governance**: Claims are approved through member voting
- **🔒 Secure**: Built on Stacks blockchain with Clarity smart contracts

## 📋 Coverage Types

| Type | ID | Max Coverage | Description |
|------|----|--------------| ------------|
| 🏥 Health | 1 | 50 STX | Medical expenses and health-related costs |
| 🔧 Equipment | 2 | 25 STX | Tools, devices, and equipment protection |
| ⚖️ Liability | 3 | 100 STX | Professional liability and legal protection |

## 🚀 Getting Started

### Prerequisites
- Clarinet installed
- Stacks wallet with STX tokens
- Basic understanding of Clarity smart contracts

### Installation

```bash
git clone <repository-url>
cd gigsure
clarinet check
```

### Deployment

```bash
clarinet deploy --testnet
```

## 📖 Usage Guide

### 1️⃣ Initialize the Contract
```clarity
(contract-call? .GigSure initialize)
```

### 2️⃣ Join the DAO
```clarity
(contract-call? .GigSure join-dao (list u1 u2))
```
*Joins with Health and Equipment coverage*

### 3️⃣ Make Additional Contributions
```clarity
(contract-call? .GigSure contribute u5000000)
```

### 4️⃣ Submit a Claim
```clarity
(contract-call? .GigSure submit-claim u10000000 u1 "Medical expenses for work injury")
```

### 5️⃣ Vote on Claims
```clarity
(contract-call? .GigSure vote-on-claim u1 true)
```

### 6️⃣ Process Claims
```clarity
(contract-call? .GigSure process-claim u1)
```

## 🔍 Read-Only Functions

### Check Pool Balance
```clarity
(contract-call? .GigSure get-pool-balance)
```

### Get Member Information
```clarity
(contract-call? .GigSure get-member-info 'SP1234...)
```

### View Claim Details
```clarity
(contract-call? .GigSure get-claim-info u1)
```

### Check Voting Power
````clarity
(contract-call? .GigSure get-member-voting-power 'SP1234...)# GigSure

