# Texas Hold'em Poker in Haskell

A complete implementation of Texas Hold'em poker written in Haskell as a university assignment.

## Overview

This project implements a fully functional Texas Hold'em poker game with multiple AI strategies and human player support. The game features:

- Complete poker hand evaluation system
- Multiple AI player strategies (Random, Passive, Aggressive, Smart)
- Human player interaction
- Proper betting rounds (pre-flop, flop, turn, river)
- Blind system implementation
- Multi-round gameplay with chip tracking
- Comprehensive tie-breaking system

## Features

### Card System
- Standard 52-card deck with suits and ranks
- Deck shuffling and dealing mechanisms
- Hand evaluation for all poker hands (Royal Flush to High Card)

### Player Strategies
- **Random**: Makes random decisions
- **Passive**: Conservative play, mostly checks and calls
- **Aggressive**: Frequent raising and betting
- **Smart**: Hand strength-based decision making
- **Human**: Interactive player input

### Game Mechanics
- Proper blind system (small blind, big blind)
- Betting rounds with fold, check, call, and raise actions
- Community cards (flop, turn, river)
- Pot management and chip distribution
- Winner determination with comprehensive tie-breaking

## Files

- `assignment.hs` - Main game implementation
- `tiebreakertestcases.hs` - Test cases for tie-breaking functionality

## How to Run

1. Ensure you have GHC (Glasgow Haskell Compiler) installed
2. Navigate to the project directory
3. Compile and run:
   ```bash
   ghc assignment.hs
   ./assignment
   ```

Or run directly with:
```bash
runhaskell assignment.hs
```

## Game Flow

1. **Setup**: 5 players (4 AI + 1 human) start with 100 chips each
2. **Dealing**: Each player receives 2 hole cards
3. **Pre-flop**: First betting round
4. **Flop**: 3 community cards dealt, second betting round
5. **Turn**: 4th community card dealt, third betting round
6. **River**: 5th community card dealt, final betting round
7. **Showdown**: Best hand wins the pot
8. **Repeat**: Game continues until only one player has chips

## Hand Rankings (Best to Worst)

1. Royal Flush
2. Straight Flush
3. Four of a Kind
4. Full House
5. Flush
6. Straight
7. Three of a Kind
8. Two Pair
9. One Pair
10. High Card

## Technical Implementation

The project demonstrates advanced Haskell concepts including:
- Custom data types and type classes
- Monadic IO operations
- List comprehensions and higher-order functions
- Pattern matching and guards
- Recursive algorithms
- Random number generation

## Dependencies

- `Data.List` - For sorting and list operations
- `System.Random` - For random number generation
- `System.Random.Shuffle` - For deck shuffling
- `Control.Monad` - For monadic operations

## Assignment Context

This was implemented as a single-file solution for a university Haskell programming assignment, focusing on functional programming principles and game logic implementation.
