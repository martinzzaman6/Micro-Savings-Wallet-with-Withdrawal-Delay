# 🐷 Micro-Savings Wallet with Withdrawal Delay

A smart contract-based digital piggy bank that helps prevent impulsive spending by implementing withdrawal delays and savings goals.

## 💡 Overview

This Clarity smart contract creates a savings mechanism where users can:
- 💰 Deposit STX tokens into their personal savings wallet
- 🎯 Set specific savings goals  
- ⏰ Configure withdrawal delays to prevent impulsive spending
- 🚨 Make emergency withdrawals with penalties
- 📊 Track their savings progress

## ✨ Features

- **🔒 Time-locked withdrawals**: Configurable delay periods (144-8640 blocks)
- **🎯 Goal-based savings**: Set target amounts and track progress
- **🚨 Emergency access**: Withdraw early with 10% penalty
- **📈 Progress tracking**: Monitor savings goals and withdrawal history
- **🛡️ Security**: Built-in protections against unauthorized access

## 🚀 Getting Started

### Prerequisites
- Clarinet CLI installed
- STX wallet with sufficient balance

### 📝 Contract Functions

#### Creating a Wallet
```clarity
(create-wallet goal-amount withdrawal-delay)
```
- `goal-amount`: Target savings amount in microSTX
- `withdrawal-delay`: Blocks to wait before withdrawals (144-8640)

#### Making Deposits
```clarity
(deposit amount)
```
- `amount`: Amount to deposit (minimum 1 STX)

#### Regular Withdrawals
```clarity
;; Step 1: Request withdrawal
(request-withdrawal amount)

;; Step 2: Execute after delay period
(execute-withdrawal request-id)
```

#### Emergency Withdrawals
```clarity
(emergency-withdrawal amount)
```
⚠️ **Note**: 10% penalty applies to emergency withdrawals

### 📖 Usage Examples

#### 1. Create a savings wallet with 30-day delay
```clarity
;; Goal: 100 STX, Delay: ~30 days (4320 blocks)
(contract-call? .micro-savings create-wallet u100000000 u4320)
```

#### 2. Deposit 10 STX
```clarity
(contract-call? .micro-savings deposit u10000000)
```

#### 3. Check withdrawal status
```clarity
(contract-call? .micro-savings get-withdrawal-status tx-sender)
```

#### 4. Request and execute withdrawal
```clarity
;; Request 5 STX withdrawal
(contract-call? .micro-savings request-withdrawal u5000000)

;; Execute after delay period (using request-id 0)
(contract-call? .micro-savings execute-withdrawal u0)
```

### 🔍 Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-wallet-balance` | Get user's current balance |
| `get-wallet-goal` | Get user's savings goal |
| `get-withdrawal-status` | Check if withdrawals are enabled |
| `get-contract-stats` | View overall contract statistics |
| `get-user-stats` | Get detailed user information |
| `check-goal-status` | Check if savings goal is reached |

### 🎯 Goal Management

#### Update your savings goal
```clarity
(contract-call? .micro-savings update-goal u200000000)
```

#### Extend withdrawal delay
```clarity
(contract-call? .micro-savings extend-withdrawal-delay u1440)
```

## 🔧 Configuration

### Constants
- **Minimum withdrawal delay**: 144 blocks (~1 day)
- **Maximum withdrawal delay**: 8640 blocks (~60 days)  
- **Emergency penalty rate**: 10%
- **Minimum deposit**: 1 STX (1,000,000 microSTX)

### Block Times
- 1 block ≈ 10 minutes on Stacks mainnet
- 144 blocks ≈ 1 day
- 1440 blocks ≈ 10 days
- 4320 blocks ≈ 30 days

## 🛡️ Security Features

- ✅ Only wallet owners can access their funds
- ✅ Withdrawal delays prevent impulsive spending
- ✅ Emergency penalties discourage frequent early withdrawals
- ✅ Input validation on all parameters
- ✅ Protection against overflow/underflow

## 📊 Error Codes

| Code | Description |
|------|-------------|
| `u100` | Unauthorized access |
| `u101` | Insufficient balance |
| `u102` | Withdrawal still locked |
| `u103` | Goal not reached |
| `u104` | Wallet already exists |
| `u105` | Wallet not found |
| `u106` | Invalid amount |
| `u107` | Invalid delay period |

## 🧪 Testing

Run the test suite:
```bash
clarinet test
```

## 📈 Use Cases

- 💍 **Wedding savings**: Lock funds for future expenses
- 🏠 **House down payment**: Build long-term savings
- 🎓 **Education fund**: Save for tuition or courses  
- 🚗 **Vehicle purchase**: Accumulate funds for a new car
- 💼 **Emergency fund**: Build financial safety net
- 🎁 **Holiday savings**: Save for vacation or gifts

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests for new functionality
5. Submit a pull request

## 📄 License

This project is open source and available under the MIT License.

---

*Built with ❤️ for the Stacks ecosystem*
