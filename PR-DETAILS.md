# Loan Insurance System

## Overview
This feature introduces a comprehensive loan insurance system that allows lenders to protect themselves against loan defaults. The system operates independently without requiring cross-contract calls, providing a self-contained insurance marketplace within the Bitcoin-backed microloan platform.

## Technical Implementation

### Key Functions and Data Structures Added

**Core Functionality:**
- `purchase-insurance`: Buy insurance coverage for loans with different tiers (basic, premium, elite)
- `file-claim`: Process insurance claims when loans default
- `cancel-insurance`: Cancel policies early with partial refunds
- `contribute-to-pool`: Contribute funds to insurance pool for rewards

**Data Structures:**
- `loan-insurance`: Maps insurance policies with coverage details, premiums, and claim status
- `user-insurance-history`: Tracks user insurance activity and scoring
- `insurance-statistics`: Global statistics for pool solvency and performance
- `premium-contributions`: Manages pool contributor shares and rewards

**Advanced Features:**
- Dynamic premium calculation based on coverage amount, tier, and duration
- Three-tier coverage system (70%, 85%, 100% coverage)
- Automated solvency ratio tracking
- Risk-based premium adjustments
- Pool contributor reward system

## Testing & Validation
- ✅ Contract passes clarinet check
- ✅ All npm tests successful 
- ✅ CI/CD pipeline configured
- ✅ Clarity v3 compliant with proper error handling

**Key Benefits:**
- Reduces lender risk exposure
- Creates additional revenue stream through premiums
- Encourages more lending activity
- Provides transparent and automated claim processing