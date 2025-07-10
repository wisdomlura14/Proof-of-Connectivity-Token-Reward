# 🌐 Proof-of-Connectivity Token Reward

A Clarity smart contract that rewards nodes in a decentralized network based on their connectivity performance, uptime, and latency metrics.

## 📋 Overview

This contract implements a token-based reward system for network nodes that:
- 🔗 Tracks node connectivity and uptime
- ⚡ Measures network latency performance  
- 🏆 Calculates rewards based on performance metrics
- 💰 Distributes tokens to high-performing nodes

## 🚀 Features

- **Node Registration**: Nodes can register to participate in the network
- **Heartbeat Tracking**: Regular connectivity checks with latency measurement
- **Reward Calculation**: Performance-based token rewards
- **Token Distribution**: Fungible token system for rewards
- **Admin Controls**: Contract owner can manage parameters

## 🛠️ Usage

### For Node Operators

#### 1. Register Your Node
```clarity
(contract-call? .proof-of-connectivity-token-reward register-node)
```

#### 2. Submit Regular Heartbeats
```clarity
(contract-call? .proof-of-connectivity-token-reward submit-heartbeat u500)
```
*Replace `u500` with your actual latency in milliseconds*

#### 3. Calculate Your Rewards
```clarity
(contract-call? .proof-of-connectivity-token-reward calculate-rewards tx-sender)
```

#### 4. Claim Your Tokens
```clarity
(contract-call? .proof-of-connectivity-token-reward claim-rewards)
```

### For Administrators

#### Update Reward Rate
```clarity
(contract-call? .proof-of-connectivity-token-reward update-reward-rate u20)
```

#### Update Minimum Uptime Threshold
```clarity
(contract-call? .proof-of-connectivity-token-reward update-min-uptime u172800)
```

#### Deactivate Problem Nodes
```clarity
(contract-call? .proof-of-connectivity-token-reward deactivate-node 'SP1ABCD...)
```

## 📊 Read-Only Functions

### Get Node Information
```clarity
(contract-call? .proof-of-connectivity-token-reward get-node-info 'SP1ABCD...)
```

### Get Node Statistics
```clarity
(contract-call? .proof-of-connectivity-token-reward get-node-stats 'SP1ABCD...)
```

### Get Token Balance
```clarity
(contract-call? .proof-of-connectivity-token-reward get-token-balance 'SP1ABCD...)
```

### Get Network Stats
```clarity
(contract-call? .proof-of-connectivity-token-reward get-total-nodes)
(contract-call? .proof-of-connectivity-token-reward get-reward-rate)
(contract-call? .proof-of-connectivity-token-reward get-min-uptime-threshold)
```

## 🎯 Reward Mechanism

- **Base Reward**: Set by admin (default: 10 tokens)
- **Uptime Bonus**: Calculated based on total uptime relative to threshold
- **Latency Penalty**: Higher latency reduces rewards
- **Minimum Threshold**: Nodes must meet minimum uptime to earn rewards

## 🔧 Development

### Prerequisites
- Clarinet CLI
- Stacks blockchain development environment

### Testing
```bash
clarinet test
```

### Deployment
```bash
clarinet deploy
```

## 📈 Token Economics

- **Initial Supply**: 1,000,000,000 tokens
- **Node Registration Bonus**: 1,000 tokens
- **Performance Rewards**: Variable based on uptime and latency
- **Token Symbol**: `connectivity-token`

## 🔒 Security Features

- Owner-only admin functions
- Input validation for latency measurements
- Balance checks before token distribution
- Node registration verification

## 📝 Error Codes

- `u100`: Owner-only operation
- `u101`: Node not found
- `u102`: Node already exists
- `u103`: Invalid input parameters
- `u104`: Insufficient balance

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes
4. Push to the branch
5. Create a Pull Request

## 📄 License

This project is open source and available under the MIT License.
