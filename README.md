# Lendora

## Overview

Lendora is a decentralized lending and borrowing protocol that allows users to supply assets, earn yield, borrow against collateral, and participate in liquidations. Interest rates adjust dynamically based on utilization to maintain balance between lenders and borrowers.

## Features

* Supply and withdraw assets
* Borrow against collateral
* Toggle deposits as collateral
* Dynamic interest rate model
* Liquidation of undercollateralized positions
* Protocol revenue through fees

## Data Structures

* **participant-deposits**: Tracks user deposits and collateral status
* **participant-loans**: Tracks borrowed amounts and accrued interest
* **pool-tokens**: Represents depositor shares in lending pools
* **rate-model-data**: Defines base rate, multipliers, and optimal utilization
* **value-feeds**: Oracle price feeds for supported assets

## Key Functions

* **initialize-lending-market**: Creates a new lending market
* **deposit-tokens**: Supply tokens and mint pool tokens
* **withdraw-tokens**: Redeem supplied tokens by burning pool tokens
* **toggle-backing**: Enable or disable assets as collateral
* **borrow-tokens**: Borrow from a pool using collateral
* **repay-loan**: Repay borrowed assets with interest
* **liquidate-position**: Liquidate unsafe positions
* **calculate-interest**: Accrue and update pool interest
* **set-value-feed**: Configure oracle price feeds

## Error Codes

* **u1000**: Unauthorized
* **u1005**: Amount cannot be zero
* **u1007**: Insufficient balance
* **u1008**: Health factor violation
* **u1011**: Position not liquidatable

## Usage Flow

1. Administrator initializes lending markets
2. Users deposit assets and receive pool tokens
3. Users toggle collateral and borrow within health limits
4. Borrowers repay loans or risk liquidation
5. Liquidators repay unsafe positions and claim collateral
6. Interest accrues and protocol fees are collected
