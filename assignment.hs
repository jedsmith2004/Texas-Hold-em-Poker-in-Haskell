import Data.List (minimumBy, sort, sortBy)
import System.Random (newStdGen, randomRIO)
import System.Random.Shuffle (shuffle')
import Foreign (new)
import Control.Monad (replicateM)

-- Step 1

data Suit = Clubs | Diamonds | Hearts | Spades
  deriving (Show, Eq, Enum, Bounded, Ord)

data Rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace
  deriving (Show, Eq, Enum, Bounded, Ord)

data Card = Card {suit :: Suit, rank :: Rank}
  deriving (Eq)

instance Show Card where
  show (Card suit rank) = show suit ++ " " ++ show rank

type Deck = [Card]

data Player = Player
  { name :: String,
    hand :: [Card],
    chips :: Int,
    strategy :: Strategy,
    hasFolded :: Bool,
    hasChecked :: Bool
  }
  deriving (Show, Eq)

data Strategy = Random | Passive | Aggressive | Smart | Human deriving (Show, Eq)

data GameState = GameState
  { players :: [Player],
    deck :: IO Deck,
    communityCards :: [Card],
    pot :: Int,
    bets :: [(Player, Int)],
    dealerPosition :: Int,
    smallBlindPos :: Int,
    bigBlindPos :: Int
  }

generateDeck :: Deck
generateDeck = [Card suit rank | suit <- [minBound .. maxBound], rank <- [minBound .. maxBound]]

shuffleDeck :: Deck -> IO Deck
shuffleDeck deck = do shuffle' deck (length deck) <$> newStdGen

dealCards :: Deck -> Int -> IO ([Card], Deck)
dealCards deck n = 
    if n > length deck
    then do
        -- Generate and shuffle a new deck
        shuffledDeck <- shuffleDeck generateDeck
        -- Deal the requested number of cards from the shuffled deck
        return (splitAt n shuffledDeck)
    else return (splitAt n deck)

-- Step 2

allSameSuit :: [Card] -> Bool
allSameSuit cards = all (\card -> suit card == suit (head cards)) cards

sortedByRank :: [Card] -> [Card]
sortedByRank = sortBy (\a b -> compare (rank a) (rank b))

isConsecutive :: [Rank] -> Bool
isConsecutive [] = True
isConsecutive [_] = True
isConsecutive (x : y : xs)
  | fromEnum y == fromEnum x + 1 = isConsecutive (y : xs)
  | otherwise = False

isRoyalFlush :: [Card] -> Bool
isRoyalFlush hand
  | not (allSameSuit hand) = False
  | map rank (sortedByRank hand)
    == [Ten, Jack, Queen, King, Ace] = True
  | otherwise = False

isStraight :: [Card] -> Bool
isStraight hand = isConsecutive (map rank (sortedByRank hand))

isStraightFlush :: [Card] -> Bool
isStraightFlush hand
  | not (allSameSuit hand) = False
  | isStraight hand = True
  | otherwise = False

countRanks :: [Card] -> [Int]
countRanks hand = [countRank r | r <- [minBound .. maxBound]]
  where
    countRank rankToCount = length (filter (\card -> rank card == rankToCount) hand)

combinations :: Int -> [Card] -> [[Card]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations k (x : xs) = map (x :) (combinations (k - 1) xs) ++ combinations k xs

evaluateCombination :: [Card] -> Int
evaluateCombination hand
  | isRoyalFlush hand = 1
  | isStraightFlush hand = 2
  | maximum (countRanks hand) == 4 = 3
  | sort (filter (> 0) (countRanks hand)) == [2, 3] = 4
  | allSameSuit hand = 5
  | isStraight hand = 6
  | maximum (countRanks hand) == 3 = 7
  | length (filter (== 2) (countRanks hand)) == 2 = 8
  | maximum (countRanks hand) == 2 = 9
  | otherwise = 10

evaluateHand :: [Card] -> Int
evaluateHand hand =
  let combs = combinations 5 hand
   in if null combs -- Check if the list is empty
        then evaluateCombination hand -- Pass through the hand if no combinations found
        else minimum (map evaluateCombination (combinations 5 hand))

getBestHand :: [Card] -> [Card]
getBestHand hand =
  let combs = combinations 5 hand
   in if null combs -- Check if combinations is empty
        then hand -- Pass through the hand if no combinations found
        else minimumBy (\x y -> compare (evaluateCombination x) (evaluateCombination y)) combs

compareHands :: Player -> Player -> [Card] -> Ordering
compareHands p1 p2 communityCards = compare score1 score2
  where
    score1 = evaluateHand (hand p1 ++ communityCards)
    score2 = evaluateHand (hand p2 ++ communityCards)

-- Tie-breaker function
tieBreaker :: Player -> Player -> [Card] -> Int -> [Player]
tieBreaker p1 p2 communityCards handRank =
  case handRank of
    -- If both players have a Royal Flush or Straight Flush, compare the highest card
    1 -> compareHighestCard p1 p2 communityCards
    2 -> compareHighestCard p1 p2 communityCards
    -- If both players have Four of a Kind, compare the four-of-a-kind card, then the kicker
    3 -> compareFourOfAKind p1 p2 communityCards
    -- For Full House, compare the trips and then the pair
    4 -> compareFullHouse p1 p2 communityCards
    -- For Flush, compare the highest card
    5 -> compareHighestCard p1 p2 communityCards
    -- For Straight, compare the highest card
    6 -> compareHighestCard p1 p2 communityCards
    -- For Three of a Kind, compare the trips
    7 -> compareThreeOfAKind p1 p2 communityCards
    -- For TwoPair, compare the higher pair first, then the second pair
    8 -> compareTwoPair p1 p2 communityCards
    -- For Pair, compare the pair, then the kicker
    9 -> comparePair p1 p2 communityCards
    -- For HighCard, compare the highest card
    10 -> compareHighCard p1 p2

-- Compare the highest card in the hand between two players
compareHighestCard :: Player -> Player -> [Card] -> [Player]
compareHighestCard p1 p2 communityCards =
  let sortedCards1 = sortedByRank (getBestHand (hand p1 ++ communityCards))
      sortedCards2 = sortedByRank (getBestHand (hand p2 ++ communityCards))
   in case compare (rank (last sortedCards1)) (rank (last sortedCards2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> [p1, p2] -- If they're equal, return both players

-- Compare the highest card in the hand between two players
compareHighCard :: Player -> Player -> [Player]
compareHighCard p1 p2 =
  let sortedCards1 = sortedByRank (hand p1)
      sortedCards2 = sortedByRank (hand p2)
   in case compare (rank (head sortedCards1)) (rank (head sortedCards2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> [p1, p2]

-- Compare Four of a Kind (compare the four cards and then the kicker)
compareFourOfAKind :: Player -> Player -> [Card] -> [Player]
compareFourOfAKind p1 p2 communityCards =
  let fourKind1 = getBestHand (hand p1 ++ communityCards)
      fourKind2 = getBestHand (hand p2 ++ communityCards)
   in case compare (rank (head fourKind1)) (rank (head fourKind2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> [p1, p2]

-- Compare Full House (compare the trips first, then the pair)
compareFullHouse :: Player -> Player -> [Card] -> [Player]
compareFullHouse p1 p2 communityCards =
  let fullHouse1 = getBestHand (hand p1 ++ communityCards)
      fullHouse2 = getBestHand (hand p2 ++ communityCards)
   in case compare (rank (head fullHouse1)) (rank (head fullHouse2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> compareHighestCard p1 p2 communityCards -- If trips are the same, compare the pair

-- Compare Three of a Kind
compareThreeOfAKind :: Player -> Player -> [Card] -> [Player]
compareThreeOfAKind p1 p2 communityCards =
  let threeKind1 = getBestHand (hand p1 ++ communityCards)
      threeKind2 = getBestHand (hand p2 ++ communityCards)
   in case compare (rank (head threeKind1)) (rank (head threeKind2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> [p1, p2]

-- Compare Two Pair (compare the higher pair first, then the second pair)
compareTwoPair :: Player -> Player -> [Card] -> [Player]
compareTwoPair p1 p2 communityCards =
  let twoPair1 = getBestHand (hand p1 ++ communityCards)
      twoPair2 = getBestHand (hand p2 ++ communityCards)
   in case compare (rank (head twoPair1)) (rank (head twoPair2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> compareHighestCard p1 p2 communityCards -- If pairs are the same, compare the kicker

-- Compare Pair (compare the pair, then the kicker)
comparePair :: Player -> Player -> [Card] -> [Player]
comparePair p1 p2 communityCards =
  let pair1 = getBestHand (hand p1 ++ communityCards)
      pair2 = getBestHand (hand p2 ++ communityCards)
   in case compare (rank (head pair1)) (rank (head pair2)) of
        GT -> [p1]
        LT -> [p2]
        EQ -> [p1, p2]

-- Iteratively apply the tie breaker to the list of tied players
tieBreakerLoop :: [Player] -> [Card] -> Int -> [Player]
tieBreakerLoop [winner] _ _ = [winner] -- If only one winner, return it
tieBreakerLoop (p1 : p2 : rest) communityCards handRank =
  let (x : newWinners) = tieBreaker p1 p2 communityCards handRank -- Compare p1 and p2
   in newWinners ++ tieBreakerLoop (x : rest) communityCards handRank -- Continue with the new winners and the rest of the list

determineWinner :: GameState -> [Player]
determineWinner gameState =
  let playersList = filter (not . hasFolded) (players gameState) -- Exclude folded players
      communityCardsList = communityCards gameState
      -- Sort players based on hand ranking
      sortedPlayers = sortBy (\p1 p2 -> compareHands p2 p1 communityCardsList) playersList
      -- Get the lowest hand score (best hand)
      lowestScore = minimum (map (\p -> evaluateHand (hand p ++ communityCardsList)) playersList)
      -- Get all players with the best score
      candidates = filter (\p -> evaluateHand (hand p ++ communityCardsList) == lowestScore) sortedPlayers
   in if length candidates == 1
        then candidates -- If there's only one candidate, return that player
        else tieBreakerLoop candidates communityCardsList lowestScore

-- Step 3

data PlayerAction = Fold | Check | Call Int | Raise Int deriving (Show)

bettingRound :: GameState -> IO GameState
bettingRound gameState = playRound (resetChecked gameState) (nextPlayerIndex (dealerPosition gameState) (players gameState)) 0

playRound :: GameState -> Int -> Int -> IO GameState
playRound state currentPlayerIdx highestBet
  | isFirstRound state = do
      let newState = initialiseBlinds state
          updatedIdx = nextPlayerIndex (nextPlayerIndex currentPlayerIdx (players state)) (players state)
          newHighestBet = maximum (map snd (bets newState))
      playRound newState updatedIdx newHighestBet
  | isRoundOver state highestBet = return state -- Round ends when all players have acted/responded
  | otherwise = do
      let currentPlayer = players state !! currentPlayerIdx
      if hasFolded currentPlayer || chips currentPlayer <= 0
        then playRound state (nextPlayerIndex currentPlayerIdx (players state)) highestBet -- Skip folded or all-in players
        else do
          action <- decideAction currentPlayer state highestBet

          let newState = applyAction state currentPlayerIdx action
          let newHighestBet = max highestBet (currentBet action)

          putStrLn $ name currentPlayer ++ " did " ++ show action

          -- Recursively call playRound for the next player
          playRound newState (nextPlayerIndex currentPlayerIdx (players newState)) newHighestBet

isFirstRound :: GameState -> Bool
isFirstRound state = null (communityCards state) && all ((== 0) . snd) (bets state)

initialiseBlinds :: GameState -> GameState
initialiseBlinds state =
  let smallBlindPlayerIdx = smallBlindPos state
      bigBlindPlayerIdx = bigBlindPos state
      smallBlindAmount = 1

      -- Determine the big blind amount based on the player's chip count
      bigBlindAmount =
        let bigBlindPlayerChips = chips (players state !! bigBlindPlayerIdx)
        in if bigBlindPlayerChips >= 2 then 2 else 1

      -- Update players' chips and their bets
      updatedSmallBlindPlayer = adjustPlayerBet (players state !! smallBlindPlayerIdx) smallBlindAmount
      updatedBigBlindPlayer = adjustPlayerBet (players state !! bigBlindPlayerIdx) bigBlindAmount

      -- Update the bets array
      newBets =
        map
          (\(player, bet) ->
            if name player == name (players state !! smallBlindPlayerIdx)
              then (updatedSmallBlindPlayer, smallBlindAmount)
              else if name player == name (players state !! bigBlindPlayerIdx)
                then (updatedBigBlindPlayer, bigBlindAmount)
                else (player, bet))
          (bets state)

      -- Update the pot
      newPot = pot state + smallBlindAmount + bigBlindAmount

      -- Update the players list
      updatedPlayers =
        replaceAtIndex
          smallBlindPlayerIdx
          updatedSmallBlindPlayer
          (replaceAtIndex bigBlindPlayerIdx updatedBigBlindPlayer (players state))
   in state {players = updatedPlayers, bets = newBets, pot = newPot}


adjustPlayerBet :: Player -> Int -> Player
adjustPlayerBet player betAmount =
  player {chips = chips player - betAmount}

replaceAtIndex :: Int -> a -> [a] -> [a]
replaceAtIndex idx newVal xs = take idx xs ++ [newVal] ++ drop (idx + 1) xs

nextPlayerIndex :: Int -> [Player] -> Int
nextPlayerIndex idx players =
  let newIndex = (idx + 1) `mod` length players
   in if hasFolded (players !! newIndex) then nextPlayerIndex newIndex players else newIndex

isRoundOver :: GameState -> Int -> Bool
isRoundOver state highestBet =
  let activePlayers = filter (\p -> not (hasFolded p) && chips p > 0) (players state)
      allMatchBet = all (\p -> playerBet p state == highestBet) activePlayers
      allChecked = all hasChecked activePlayers
   in (length activePlayers <= 1) -- All but one player has folded or has no chips
        || (highestBet > 0 && allMatchBet) -- All active players have matched the highest bet
        || allChecked -- All active players who haven't folded have checked

playerBet :: Player -> GameState -> Int
playerBet player state = 
  let playerName = name player
  in maybe 0 id (lookup playerName [(name p, bet) | (p, bet) <- bets state])

applyAction :: GameState -> Int -> PlayerAction -> GameState
applyAction state playerIdx action =
  let currentPlayer = players state !! playerIdx
      updatedPlayer = case action of
        Fold -> currentPlayer {hasFolded = True}
        Check -> currentPlayer {hasChecked = True}
        Call amount -> currentPlayer {chips = chips currentPlayer - amount}
        Raise amount ->
          currentPlayer {chips = chips currentPlayer - amount}
      updatedPlayers = replaceAtIndex playerIdx updatedPlayer (players state)
      newBets = updateBets (bets state) currentPlayer action
      newPot = pot state + potContribution action
   in state {players = updatedPlayers, bets = newBets, pot = newPot}

decideAction :: Player -> GameState -> Int -> IO PlayerAction
decideAction player state highestBet = do
  let oldHighestBet = maximum (map snd (bets state))
  let minRaise = max highestBet oldHighestBet + 1
  let maxRaise = chips player

  if minRaise > maxRaise
    then return Fold
    else do
      action <- case strategy player of
        Random -> do
          let choices =
                if highestBet == 0
                  then [Fold, Check, Raise 0]
                  else [Fold, Call 0, Raise 0]
          choiceIndex <- randomRIO (0, length choices - 1)
          return (choices !! choiceIndex)
        Passive -> do
          if highestBet == 0
            then return Check -- Only checks if no bet has been made
            else return (if chips player >= highestBet then Call 0 else Fold) -- Calls or folds
        Aggressive -> do
          let choices =
                if highestBet == 0
                  then [Check, Raise 0, Raise 0] -- More often raises
                  else [Call 0, Raise 0, Raise 0] -- Aggressive players often raise
          choiceIndex <- randomRIO (0, length choices - 1)
          return (choices !! choiceIndex)
        Smart -> do
          let handStrength = evaluateHand (hand player ++ communityCards state)
              raiseFactor = (6 - fromIntegral handStrength) / 5 -- Scale: 100% for rank 1, 0% for rank 6
              raiseAmount = round (fromIntegral minRaise + raiseFactor * fromIntegral (maxRaise - minRaise))
              constrainedRaise = max minRaise (min maxRaise raiseAmount) -- Ensure it's within bounds

          if handStrength <= 6 -- If the hand is strong (e.g., Royal Flush, Straight Flush, etc.)
            then return (Raise constrainedRaise)
            else
              if highestBet == 0
                then return Check -- Check if no bet has been made
                else return (if chips player >= highestBet then Call 0 else Fold) -- Calls or folds
        Human -> do
          getAction state player highestBet minRaise maxRaise

      -- Handle Raise action
      case action of
        Raise 0 -> do
          raiseAmount <- randomRIO (minRaise, maxRaise)
          return (Raise raiseAmount)
        Call _ -> return (Call (minRaise - 1))
        _ -> return action

-- Function to parse input into PlayerAction based on highestBet
parseAction :: String -> Int -> Int -> Int -> Maybe PlayerAction
parseAction input highestBet minRaise maxRaise = case words input of
  ["Fold"] -> Just Fold
  ["Check"]
    | highestBet == 0 -> Just Check  -- Only allow Check if highestBet is 0
    | otherwise -> Nothing         -- Don't allow Check if highestBet > 0
  ["Call"]
    | highestBet /= 0 -> Just (Call (minRaise - 1))  -- Call action with the calculated value
    | otherwise -> Nothing  -- Don't allow Call if no bet has been made (highestBet == 0)
  ["Raise", n] 
    | all (`elem` "0123456789") n && read n >= minRaise && read n <= maxRaise 
    -> Just (Raise (read n))  -- Raise action with the parsed amount
  _ -> Nothing

-- Function to get sanitized input based on highestBet and player name
getAction :: GameState -> Player -> Int -> Int -> Int -> IO PlayerAction
getAction state player highestBet minRaise maxRaise = do
  -- Construct the prompt message dynamically
  let availableActions = 
        if highestBet == 0 
        then "[Fold, Check, Raise <amount>]"  -- If no bet has been placed, show Check
        else "[Fold, Call, Raise <amount>]"  -- Otherwise, show Call or Raise options
  
  putStrLn $ "Your Hand: " ++ show (hand player) ++ " Chips: " ++ show (chips player)
  putStrLn $ (name player) ++ ": Enter your action " ++ availableActions
  
  input <- getLine
  
  -- Parse the action based on the input
  case parseAction input highestBet minRaise maxRaise of
    Just action -> return action
    Nothing -> do
      putStrLn "Invalid input. Please enter Fold, Check, Call <amount>, or Raise <amount>."
      getAction state player highestBet minRaise maxRaise  -- Recursive call to prompt again


updateBets :: [(Player, Int)] -> Player -> PlayerAction -> [(Player, Int)]
updateBets bets player action =
  case action of
    Fold -> bets -- Folding does not affect bets
    Check -> bets -- Checking does not affect bets
    Call amount -> updatePlayerBet player amount
    Raise amount -> updatePlayerBet player amount
  where
    updatePlayerBet p amount =
      map (\(pl, bet) -> if name pl == name p then (pl, amount) else (pl, bet)) bets

currentBet :: PlayerAction -> Int
currentBet (Call amount) = amount
currentBet (Raise amount) = amount
currentBet Check = 0
currentBet Fold = 0

potContribution :: PlayerAction -> Int
potContribution action = case action of
  Call amount -> amount
  Raise amount -> amount
  _ -> 0

-- Function to deal hole cards to players
dealHoleCards :: GameState -> IO GameState
dealHoleCards state = do
  currentDeck <- deck state
  -- Deal cards
  (holeCards, updatedDeck) <- dealCards currentDeck (length (players state) * 2)
  -- Update players with their hole cards
  let updatedPlayers = zipWith
                        (\player idx -> player { hand = take 2 (drop (2 * idx) holeCards) })
                        (players state)
                        [0 ..]
  -- Return the updated game state
  return state { players = updatedPlayers, deck = return updatedDeck }


-- Function to deal community cards
dealFlopCards :: GameState -> IO GameState
dealFlopCards state = do
  currentDeck <- deck state
  -- Deal three cards for the flop
  (flop, updatedDeck) <- dealCards currentDeck 3
  -- Update the game state with the new community cards and deck
  return state {communityCards = flop, deck = return updatedDeck}

dealCommunityCard :: GameState -> IO GameState
dealCommunityCard state = do
  currentDeck <- deck state
  (card, updatedDeck) <- dealCards currentDeck 1
  return state {communityCards = communityCards state ++ card, deck = return updatedDeck}

-- Function to check if only one player remains with chips
onlyOnePlayerRemaining :: GameState -> Bool
onlyOnePlayerRemaining state = length (filter (\p -> chips p > 0) (players state)) == 1

resetChecked :: GameState -> GameState
resetChecked state =
  let updatedPlayers = map (\player -> player {hasChecked = False}) (players state)
   in state {players = updatedPlayers}

playersNotFolded :: GameState -> [Player]
playersNotFolded state = [player | player <- players state, not (hasFolded player)]

-- Function to split the pot, reset bets and pot, and reset the hasFolded field of players
splitPotAndReset :: GameState -> [Player] -> GameState
splitPotAndReset state winners =
  let totalPot = pot state
      numWinners = length winners

      -- Calculate the amount each winner receives, and find the remainder
      (amountPerWinner, remainder) = totalPot `divMod` numWinners

      winnerLowestIdx = head winners

      -- Update players' chips based on whether they are winners or not
      updatedPlayers =
        map
          ( \player ->
              if player `elem` winners
                then 
                  -- If it's the winner closest to the dealer, give the extra chip if there is one
                  if player == winnerLowestIdx && remainder > 0
                    then player {chips = chips player + amountPerWinner + remainder, hasFolded = False, hasChecked = False}
                    else player {chips = chips player + amountPerWinner, hasFolded = False, hasChecked = False}
                else
                  -- If the player is not a winner, update the hasFolded state
                  if chips player == 0
                    then player {hasFolded = True, hasChecked = False}
                    else player {hasFolded = False, hasChecked = False}
          )
          (players state)
   in state {players = updatedPlayers, pot = 0, bets = map (,0) updatedPlayers, communityCards = []}

iterateDealer :: GameState -> GameState
iterateDealer state =
  let numPlayers = length (players state)

      -- Update the dealer position to the next player
      newDealerPos = nextPlayerIndex (dealerPosition state) (players state)

      -- Small blind position is the next player after the dealer
      newSmallBlindPos = nextPlayerIndex newDealerPos (players state)

      -- Big blind position is the next player after the small blind
      newBigBlindPos = nextPlayerIndex newSmallBlindPos (players state)
   in state
        { dealerPosition = newDealerPos,
          smallBlindPos = newSmallBlindPos,
          bigBlindPos = newBigBlindPos
        }

playMultipleRounds :: GameState -> Int -> IO GameState
playMultipleRounds state roundCount
  | roundCount >= 100 = return state -- Stop after 100 rounds
  | otherwise = do
      putStrLn $ "Round " ++ show (roundCount + 1)
      newState <- playBettingRound state
      
      mapM_ (\p -> putStrLn $ name p ++ "'s hand: " ++ show (hand p) ++ " Score: " ++ show (evaluateHand (hand p ++ communityCards newState))) (players newState)

      let newWinner = if length (playersNotFolded state) > 1 then determineWinner newState
                      else playersNotFolded state
      let newResetState = iterateDealer $ splitPotAndReset newState newWinner
      putStrLn ""
      mapM_ (\winner -> putStrLn $ " Winner; Name: " ++ name winner) newWinner
      putStrLn ""
      
      if onlyOnePlayerRemaining newResetState
        then return newResetState -- End the game if only one player remains
        else playMultipleRounds newResetState (roundCount + 1)

playBettingRound :: GameState -> IO GameState
playBettingRound state = do
  preFlopCards <- dealHoleCards state
  putStrLn $ "Community Cards: " ++ show(communityCards preFlopCards)
  preFlopRound <- bettingRound preFlopCards
  if length (playersNotFolded state) > 1 then do
    flopCards <- dealFlopCards preFlopRound
    putStrLn $ "Community Cards: " ++ show(communityCards flopCards)
    flopRound <- bettingRound flopCards
    if length (playersNotFolded state) > 1 then do
        turnCards <- dealCommunityCard flopRound
        putStrLn $ "Community Cards: " ++ show(communityCards turnCards)
        turnRound <- bettingRound turnCards
        if length (playersNotFolded state) > 1 then do
            riverCards <- dealCommunityCard turnRound
            putStrLn $ "Community Cards: " ++ show(communityCards riverCards)
            bettingRound riverCards
        else return turnRound  -- Only one player remains after the turn round
    else return flopRound  -- Only one player remains after the flop round
  else return preFlopRound -- Only one player remains after the pre-flop round

gameLoop :: IO [Player]
gameLoop = do
  let initialPlayers =
        [ Player "Random Player" [] 100 Random False False,
          Player "Passive Player" [] 100 Passive False False,
          Player "Aggressive Player" [] 100 Aggressive False False,
          Player "Smart Player" [] 100 Smart False False,
          Player "Human Player" [] 100 Human False False
        ]
  let initialGameState = GameState initialPlayers (shuffleDeck generateDeck) [] 0 (map (, 0) initialPlayers) 0 1 2
  finalState <- playMultipleRounds initialGameState 0

  let maxChips = maximum (map chips (players finalState))
  let winners = filter (\p -> chips p == maxChips) (players finalState)

  putStrLn "Winner(s):"
  mapM_ (\winner -> putStrLn $ "Name: " ++ name winner ++ ", Chips: " ++ show (chips winner)) winners

  return winners

testPlayer :: Player
testPlayer = Player "Human Player" [] 100 Passive False False

testPlayers :: [Player]
testPlayers = [ Player "Random Player" [] 100 Random False False,
                Player "Passive Player" [] 100 Passive False False,
                Player "Aggressive Player" [] 100 Aggressive False False,
                Player "Smart Player" [] 100 Smart False False,
                Player "Human Player" [] 100 Human False False
              ]

testHand :: [Card] 
testHand = [Card Hearts Ace, Card Diamonds Ace, Card Spades Ace, Card Clubs Ten, Card Hearts Ten, Card Spades Three, Card Hearts Two]

testGameState :: GameState
testGameState = GameState testPlayers (shuffleDeck generateDeck) [] 0 (map (, 0) testPlayers) 0 1 2