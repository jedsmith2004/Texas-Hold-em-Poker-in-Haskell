import System.Random (newStdGen, randomRIO)
import System.Random.Shuffle (shuffle')
import Data.List (sortBy, sort, minimumBy)

data Suit = Clubs | Diamonds | Hearts | Spades
            deriving (Show, Eq, Enum, Bounded, Ord)
data Rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace 
            deriving (Show, Eq, Enum, Bounded, Ord)

data Card = Card { suit :: Suit, rank :: Rank }
            deriving (Show, Eq)

type Deck = [Card]

data Player = Player 
    { name :: String,
      hand :: [Card],
      chips :: Int,
      dealer :: Bool,
      strategy :: Strategy
    } deriving (Show, Eq)

data Strategy = Random  deriving (Show, Eq)

data GameState = GameState 
  { players         :: [Player],
    deck            :: Deck,
    communityCards  :: [Card],
    pot             :: Int,
    bets            :: [(Player, Int)],
    dealerPosition  :: Int,
    smallBlindPos   :: Int,
    bigBlindPos     :: Int
  }

generateDeck :: Deck
generateDeck = [Card suit rank | suit <- [minBound .. maxBound], rank <- [minBound .. maxBound]]

shuffleDeck :: Deck -> IO Deck
shuffleDeck deck = do shuffle' deck (length deck) <$> newStdGen

dealCards :: Deck -> Int -> ([Card], Deck)
dealCards deck n = splitAt n deck

allSameSuit :: [Card] -> Bool
allSameSuit cards = all (\card -> suit card == suit (head cards)) cards

sortedByRank :: [Card] -> [Card]
sortedByRank = sortBy (\a b -> compare (rank a) (rank b))

isConsecutive :: [Rank] -> Bool
isConsecutive [] = True
isConsecutive [_] = True
isConsecutive (x:y:xs)
  | fromEnum y == fromEnum x + 1 = isConsecutive (y:xs)
  | otherwise = False

isRoyalFlush :: [Card] -> Bool
isRoyalFlush hand
    | not(allSameSuit hand)         = False
    | map rank (sortedByRank hand) ==
      [Ten, Jack, Queen, King, Ace] = True
    | otherwise                     = False

isFlush :: [Card] -> Bool
isFlush hand = isConsecutive (map rank (sortedByRank hand))

isStraightFlush :: [Card] -> Bool
isStraightFlush hand
    | not(allSameSuit hand) = False
    | isFlush hand = True
    | otherwise = False

countRanks :: [Card] -> [Int]
countRanks hand = [countRank r | r <- [minBound .. maxBound]]
  where
    countRank rankToCount = length (filter (\card -> rank card == rankToCount) hand)

combinations :: Int -> [Card] -> [[Card]]
combinations 0 _  = [[]]
combinations _ [] = []
combinations k (x:xs) = map (x :) (combinations (k - 1) xs) ++ combinations k xs

evaluateCombination :: [Card] -> Int
evaluateCombination hand
    | isRoyalFlush hand                               = 1
    | isStraightFlush hand                            = 2
    | maximum (countRanks hand) == 4                  = 3
    | sort (filter (> 0) (countRanks hand)) == [2, 3] = 4
    | allSameSuit hand                                = 5
    | isFlush hand                                    = 6
    | maximum (countRanks hand) == 3                  = 7
    | length (filter (== 2) (countRanks hand)) == 2   = 8
    | maximum (countRanks hand) == 2                  = 9
    | otherwise                                       = 10

evaluateHand :: [Card] -> Int
evaluateHand hand = minimum (map evaluateCombination (combinations 5 hand))

getBestHand :: [Card] -> [Card]
getBestHand hand =
  let bestCombination = minimumBy (\x y -> compare (evaluateCombination x) (evaluateCombination y)) (combinations 5 hand)
  in bestCombination


compareHands :: Player -> Player -> [Card] -> Ordering
compareHands p1 p2 communityCards = compare score1 score2
  where
    score1 = evaluateHand (hand p1 ++ communityCards)
    score2 = evaluateHand (hand p2 ++ communityCards)

-- Tie-breaker function
-- Tie-breaker function that returns a list of winning players
tieBreaker :: Player -> Player -> [Card] -> Int -> [Player]
tieBreaker p1 p2 communityCards handRank =
    case handRank of
        -- If both players have a Royal Flush or Straight Flush, compare the highest card
        1 -> compareHighestCard p1 p2 communityCards
        2 -> compareHighestCard p1 p2 communityCards
        
        -- If both players have Four of a Kind, compare the four-of-a-kind card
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
         EQ -> [p1, p2]  -- If they're equal, return both players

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
         EQ -> compareHighestCard p1 p2 communityCards  -- If trips are the same, compare the pair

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
         EQ -> compareHighestCard p1 p2 communityCards  -- If pairs are the same, compare the kicker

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
tieBreakerLoop [winner] _ _ = [winner]  -- If only one winner, return it
tieBreakerLoop (p1:p2:rest) communityCards handRank =
    let (x:newWinners) = tieBreaker p1 p2 communityCards handRank  -- Compare p1 and p2
    in newWinners ++ tieBreakerLoop (x : rest) communityCards handRank  -- Continue with the new winners and the rest of the list

determineWinner :: GameState -> [Player]
determineWinner gameState =
    let playersList = players gameState
        communityCardsList = communityCards gameState
        -- Sort players based on hand ranking (using compareHands)
        sortedPlayers = sortBy (\p1 p2 -> compareHands p2 p1 communityCardsList) playersList
        -- Get the lowest hand score (best hand)
        lowestScore = minimum (map (\p -> evaluateHand (hand p ++ communityCardsList)) playersList)
        -- Get all players with the best score
        candidates = filter (\p -> evaluateHand (hand p ++ communityCardsList) == lowestScore) sortedPlayers
    in if length candidates == 1
       then candidates  -- If there's only one candidate, return that player
       else tieBreakerLoop candidates communityCardsList lowestScore



bettingRound :: GameState -> IO GameState
bettingRound gameState = do
    let activePlayers = filter (\p -> chips p > 0) (players gameState)
    let initialBets = replicate (length activePlayers) 0
    (updatedPlayers, updatedBets, updatedPot) <- processTurns activePlayers initialBets 0 (pot gameState)
    return gameState { players = updatedPlayers, bets = zip updatedPlayers updatedBets, pot = updatedPot }

processTurns :: [Player] -> [Int] -> Int -> Int -> IO ([Player], [Int], Int)
processTurns [] bets maxBet pot = return ([], bets, pot)  -- All turns completed
processTurns (p:ps) (b:bs) maxBet pot = do
    action <- playerAction p b maxBet pot
    case action of
        Fold -> do
            (restPlayers, restBets, finalPot) <- processTurns ps bs maxBet pot
            return (restPlayers, b : restBets, finalPot)  -- Player is skipped
        Call -> do
            let callAmount = maxBet - b
                updatedChips = chips p - callAmount
                updatedPlayer = p { chips = updatedChips }
                updatedPot = pot + callAmount
            (restPlayers, restBets, finalPot) <- processTurns ps bs maxBet updatedPot
            return (updatedPlayer : restPlayers, (b + callAmount) : restBets, finalPot)
        Bet amount -> do
            let updatedChips = chips p - amount
                updatedPlayer = p { chips = updatedChips }
                updatedPot = pot + amount
                newMaxBet = max b (b + amount)
            (restPlayers, restBets, finalPot) <- processTurns ps bs newMaxBet updatedPot
            return (updatedPlayer : restPlayers, (b + amount) : restBets, finalPot)
        Raise amount -> do
            let raiseAmount = amount
                updatedChips = chips p - raiseAmount
                updatedPlayer = p { chips = updatedChips }
                updatedPot = pot + raiseAmount
                newMaxBet = max maxBet (b + raiseAmount)
            (restPlayers, restBets, finalPot) <- processTurns ps bs newMaxBet updatedPot
            return (updatedPlayer : restPlayers, (b + raiseAmount) : restBets, finalPot)

data PlayerAction = Fold | Call | Bet Int | Raise Int

playerAction :: Player -> Int -> Int -> Int -> IO PlayerAction
playerAction player currentBet maxBet pot = do
    case strategy player of
        Random -> decideRandom player currentBet maxBet pot

decideRandom :: Player -> Int -> Int -> Int -> IO PlayerAction
decideRandom player currentBet maxBet pot = do
    let options = if chips player > maxBet - currentBet
                  then [Fold, Call, Bet (minBet player), Raise (minRaise player)]
                  else [Fold, Call]
    randomIndex <- randomRIO (0, length options - 1)  -- Generate a random index
    return (options !! randomIndex)

-- Calculate the minimum bet a player can make
minBet :: Player -> Int
minBet player = min (chips player) 10  -- Example: Fixed small bet of 10

-- Calculate the minimum raise amount
minRaise :: Player -> Int
minRaise player = min (chips player) 20  -- Example: Fixed raise amount of 20




-- Test cases

-- Straight flush - Player 1 win
testCase1 :: GameState
testCase1 = GameState
  { players = 
      [ Player "Player 1" [Card Clubs Queen, Card Clubs Jack] 1000 False Random
      , Player "Player 2" [Card Clubs Seven, Card Clubs Six] 1000 False Random ],
    deck = [],
    communityCards = [Card Clubs Ten, Card Clubs Nine, Card Clubs Eight, Card Clubs Two, Card Hearts Five],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Four of a kind - Player 1 Win
testCase2 :: GameState
testCase2 = GameState
  { players = 
      [ Player "Player 1" [Card Clubs Ace, Card Hearts Four] 1000 False Random
      , Player "Player 2" [Card Diamonds Ten, Card Spades Ten] 1000 False Random ],
    deck = [],
    communityCards = [Card Hearts Ace, Card Spades Ace, Card Diamonds Ace, Card Clubs Ten, Card Hearts Ten],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Four of a kind kicker - Player 2 Win
testCase3 :: GameState
testCase3 = GameState
  { players = 
      [ Player "Player 1" [Card Spades Ten, Card Hearts Eight] 1000 False Random
      , Player "Player 2" [Card Spades King, Card Hearts Queen] 1000 False Random ],
    deck = [],
    communityCards = [Card Hearts Ace, Card Spades Ace, Card Diamonds Ace, Card Clubs Ace, Card Diamonds Three],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Full house - Player 2 Win
testCase4 :: GameState
testCase4 = GameState
  { players = 
      [ Player "Player 1" [Card Clubs King, Card Spades Ace] 1000 False Random
      , Player "Player 2" [Card Diamonds Ace, Card Clubs Ace] 1000 False Random ],
    deck = [],
    communityCards = [Card Spades King, Card Diamonds King, Card Hearts Ace, Card Clubs Three, Card Clubs Seven],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Full house same - Player 2 Win
testCase5 :: GameState
testCase5 = GameState
  { players = 
      [ Player "Player 1" [Card Diamonds Jack, Card Hearts Four] 1000 False Random
      , Player "Player 2" [Card Diamonds King, Card Diamonds Two] 1000 False Random ],
    deck = [],
    communityCards = [Card Hearts Ace, Card Spades Ace, Card Diamonds Ace, Card Clubs Four, Card Clubs King],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Two flush - Player 1 Win
testCase6 :: GameState
testCase6 = GameState
  { players = 
      [ Player "Player 1" [Card Clubs King, Card Spades Four] 1000 False Random
      , Player "Player 2" [Card Clubs Queen, Card Diamonds Seven] 1000 False Random ],
    deck = [],
    communityCards = [Card Clubs Six, Card Hearts Four, Card Clubs Ten, Card Clubs Eight, Card Clubs Three],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- All same - draw
testCase7 :: GameState
testCase7 = GameState
  { players = 
      [ Player "Player 1" [Card Hearts Ace, Card Clubs King] 1000 False Random
      , Player "Player 2" [Card Clubs Ace, Card Hearts Queen] 1000 False Random ],
    deck = [],
    communityCards = [Card Hearts Jack, Card Hearts Two, Card Clubs Two, Card Hearts Five, Card Clubs Five],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- More than one straight - Player 2
testCase8 :: GameState
testCase8 = GameState
  { players = 
      [ Player "Player 1" [Card Hearts Six, Card Spades Five] 1000 False Random
      , Player "Player 2" [Card Diamonds Ten, Card Spades Six] 1000 False Random ],
    deck = [],
    communityCards = [Card Spades Nine, Card Hearts King, Card Diamonds Ace, Card Spades Eight, Card Spades Seven],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Three of a kind - Player 2
testCase9 :: GameState
testCase9 = GameState
  { players = 
      [ Player "Player 1" [Card Hearts Eight, Card Spades King] 1000 False Random
      , Player "Player 2" [Card Spades Nine, Card Hearts Nine] 1000 False Random ],
    deck = [],
    communityCards = [Card Diamonds Seven, Card Clubs Four, Card Diamonds Eight, Card Diamonds Nine, Card Clubs Eight],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Three of a kind same - Player 1
testCase10 :: GameState
testCase10 = GameState
  { players = 
      [ Player "Player 1" [Card Spades Ten, Card Hearts Two] 1000 False Random
      , Player "Player 2" [Card Diamonds Seven, Card Clubs Six] 1000 False Random ],
    deck = [],
    communityCards = [Card Spades Queen, Card Hearts Queen, Card Clubs Queen, Card Diamonds Four, Card Clubs Five],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Identical two pair - Player 1
testCase11 :: GameState
testCase11 = GameState
  { players = 
      [ Player "Player 1" [Card Spades Jack, Card Spades Two] 1000 False Random
      , Player "Player 2" [Card Hearts Ten, Card Hearts Nine] 1000 False Random ],
    deck = [],
    communityCards = [Card Spades Eight, Card Diamonds Eight, Card Clubs Four, Card Hearts Four, Card Clubs Three],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Identical high cards - Player 1
testCase12 :: GameState
testCase12 = GameState
  { players = 
      [ Player "Player 1" [Card Hearts King, Card Diamonds Nine] 1000 False Random
      , Player "Player 2" [Card Diamonds King, Card Spades Eight] 1000 False Random ],
    deck = [],
    communityCards = [Card Spades Two, Card Hearts Four, Card Clubs Queen, Card Diamonds Six, Card Hearts Ten],
    pot = 200,
    bets = [],
    dealerPosition = 0,
    smallBlindPos = 0,
    bigBlindPos = 0
  }

-- Main function to run the test cases
main :: IO ()
main = do
  let results1 = determineWinner testCase1
  let results2 = determineWinner testCase2
  let results3 = determineWinner testCase3
  let results4 = determineWinner testCase4
  let results5 = determineWinner testCase5
  let results6 = determineWinner testCase6
  let results7 = determineWinner testCase7
  let results8 = determineWinner testCase8
  let results9 = determineWinner testCase9
  let results10 = determineWinner testCase10
  let results11 = determineWinner testCase11
  let results12 = determineWinner testCase12
  
  print "Test Case 1 Result:"
  print results1
  print "Test Case 2 Result:"
  print results2
  print "Test Case 3 Result:"
  print results3
  print "Test Case 4 Result:"
  print results4
  print "Test Case 5 Result:"
  print results5
  print "Test Case 6 Result:"
  print results6
  print "Test Case 7 Result:"
  print results7
  print "Test Case 8 Result:"
  print results8
  print "Test Case 9 Result:"
  print results9
  print "Test Case 10 Result:"
  print results10
  print "Test Case 11 Result:"
  print results11
  print "Test Case 12 Result:"
  print results12



-- simulateGames :: Int -> IO ()
-- simulateGames numGames = do
--   winners <- replicateM numGames gameLoop  -- Simulate multiple games
--   let winnerNames = map (name . head) winners  -- Get the names of the winners
--       tally = countWins winnerNames  -- Tally the wins using a helper function
--   putStrLn "Win Tally:"
--   mapM_ (\(player, wins) -> putStrLn $ player ++ ": " ++ show wins) tally  -- Display the wins

-- -- Helper function to count wins from a list of winner names
-- countWins :: [String] -> [(String, Int)]
-- countWins winnerNames = countWins' winnerNames []  -- Initialize the accumulator as an empty list

-- -- Accumulator function to tally the wins
-- countWins' :: [String] -> [(String, Int)] -> [(String, Int)]
-- countWins' [] tally = tally  -- Base case: when no names are left, return the tally
-- countWins' (name:rest) tally =
--   let updatedTally = case lookup name tally of
--                        Just count -> map (\(p, c) -> if p == name then (p, c + 1) else (p, c)) tally  -- Increment the count for the player
--                        Nothing -> (name, 1) : tally  -- If the player isn't in the tally, add them with a win count of 1
--   in countWins' rest updatedTally  -- Recurse with the remaining names

-- testPlayer :: Player
-- testPlayer = Player "Random Player" [Card Hearts King, Card Diamonds Nine] 1000 Random False False

-- testPlayers :: [Player]
-- testPlayers = [ Player "Human Player" [] 1000 Human False False,
--           Player "Passive Player" [] 1000 Passive False False,
--           Player "Aggressive Player" [] 1000 Aggressive False False,
--           Player "Smart Player" [] 1000 Smart False False
--         ]

-- testHand :: [Card] 
-- testHand = [Card Hearts Ace, Card Diamonds Ace, Card Spades Ace, Card Clubs Ten, Card Hearts Ten, Card Spades Three, Card Hearts Two]

-- testGameState :: GameState
-- testGameState = GameState testPlayers (shuffleDeck generateDeck) [] 0 (map (, 0) testPlayers) 0 1 2