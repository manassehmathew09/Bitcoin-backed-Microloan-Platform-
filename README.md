# Bitcoin-backed Microloan Platform 
A decentralized peer-to-peer lending platform where users can get STX loans by providing BTC as collateral.

## 🌟 Features

- Create loan requests with BTC collateral
- Fund loans and earn interest
- Automated loan management and liquidation
- Configurable collateral ratios and platform fees

## 📝 Contract Functions

### For Borrowers
- `create-loan`: Request a loan by specifying amount, collateral, interest rate, and term
- `repay-loan`: Repay an active loan with interest

### For Lenders
- `fund-loan`: Fund a pending loan request
- `liquidate-loan`: Liquidate defaulted loans after term expiration

### Read-only Functions
- `get-loan`: Get details of a specific loan
- `get-user-loans`: Get all active loans for a user

## 🔧 Usage

1. Deploy the contract
2. Borrowers create loan requests with BTC collateral
3. Lenders can browse and fund loan requests
4. Borrowers repay loans with interest
5. System automatically handles loan status and liquidations

## ⚠️ Requirements

- Clarinet
- STX wallet
- BTC wallet for collateral

## 🚀 Getting Started

```bash
clarinet contract call create-loan amount-stx collateral-btc interest-rate term-length
```
```

