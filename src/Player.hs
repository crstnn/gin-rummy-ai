-- | A Gin Rummy player, written in 2020.
module Player where

import Cards
import Rummy
import qualified Parser as P
import Data.List
import Data.Ord
import Data.Maybe
import Prelude
import Control.Applicative 
import Control.Monad
import Data.Monoid
import Data.Ratio -- 3%8 -> 3/8
import Data.Char
-- import Debug.Trace

-- Which pile to draw from
pickCard :: Card
  -> (Score, Score)
  -> Maybe String
  -> Maybe Draw
  -> [Card]
  -> (Draw, String)
pickCard lastDCard score mem opponentDraw hand
    | handScore handIncTopOfDiscard <= handScore hand = 
      (Discard, (stateMatrixToMem (doHandUpdate handIncTopOfDiscard currMatrix)) ++ (scoreToMem memScore)) -- Pick from DISCARD case
    | otherwise = 
      (Stock, (stateMatrixToMem $ updateCardsToMatrix 3 [lastDCard] (doHandUpdate hand currMatrix)) ++ (scoreToMem memScore)) -- Pick from STOCK case
    where
      handIncTopOfDiscard :: [Card]
      handIncTopOfDiscard = hand ++ [lastDCard]
      memMatrix:: [Int]
      memScore:: [Int]
      [memMatrix, memScore] = parseMem currMem -- parsing memory into it's two respective parts
      currMem:: String
      currMem 
        | mem == Nothing || isScoreDelta score (last $ parseMem $ removeJust mem) = ((initialString 52) ++ ";000;000") -- at the start of every game re-initialise memory
        | otherwise = removeJust mem
      currMatrix:: [Int]
      currMatrix -- adjusting placement of the card atop the discard pile in the matrix
        | isOppMoveEq opponentDraw (Just Discard) = updateFirstInstanceOfElement 2 3 memMatrix
        | isOppMoveEq opponentDraw (Just Stock) = updateFirstInstanceOfElement 0 3 memMatrix
        | otherwise = memMatrix

-- checking move of opponent (whether discard or stock)
isOppMoveEq :: Maybe Draw -> Maybe Draw -> Bool
isOppMoveEq (Just Discard) (Just Discard) = True
isOppMoveEq (Just Stock) (Just Stock) = True
isOppMoveEq _ _ = False  

-- used to check if a new game has started
isScoreDelta :: (Score, Score) -> [Int] -> Bool
isScoreDelta memScore [a, b] = memScore == (a::Score, b::Score)
isScoreDelta _ _ = undefined -- To ensure exhaustive pattern matching (only necessary on server - but it should never reach this case)

detuplify :: (a,a) -> [a]
detuplify (a,b) = [a,b]

-- checks for elements existence and if it exists replaces its value in the list returning the new modified list
updateFirstInstanceOfElement :: Int -> Int -> [Int] -> [Int]
updateFirstInstanceOfElement newElem ele lst
  | elem ele lst = concat $ pairwiseMap newElem $ splitAtIndices lst ([removeJust $ elemIndex ele lst])
  | otherwise = lst

-- returns score of hand
handScore :: [Card] -> Int
handScore [] = 0 
handScore cards = getMeldScore $ filter (isDeadwood) (makeMelds' cards)

-- given the current hand of the A.I. updates the matrix to the appropriate value 1 (see report)
doHandUpdate :: [Card] -> [Int] -> [Int]
doHandUpdate hand matrix = updateCardsToMatrix 1 hand matrix

-- due to the flattened matrix the cards are stored by position within the matrix (this performs the calculation)
indexMatrixByCard :: Card -> Int
indexMatrixByCard (Card s r) = ((fromEnum s) * 13) + (fromEnum r)

-- splits a list at indices given a list of indices (used when updating the matrix)
splitAtIndices :: [Int] -> [Int] -> [[Int]]
splitAtIndices xs indexList = split' xs (zipWith subtract (0:indexList) indexList) 
  where split' [] _ = []
        split' xS (idx:idxList) = 
          let (f, l) = splitAt idx xS 
          in f : split' l idxList
        split' xS _ = [xS]

-- Given a set of cards the matrix is then updated to a specified value returning that now matrix
updateCardsToMatrix :: Int -> [Card] -> [Int] -> [Int]
updateCardsToMatrix mVal cards matrix = concat $ pairwiseMap mVal (splitAtIndices matrix (sort $ map indexMatrixByCard cards))

-- used in conjunction with splitAtIndices each head of the lists of lists is updated
pairwiseMap :: Int -> [[Int]] -> [[Int]]
pairwiseMap mVal (o:t:xs) = [o] ++ [[mVal]] ++ pairwiseMap mVal ([tail t] ++ xs)
pairwiseMap _ (t:_) =  [t]
pairwiseMap _ _ = undefined -- To ensure exhaustive pattern matching (only necessary on server - but it should never reach this case)

-- given the matrix returns the final string - making up part of the memory
stateMatrixToMem :: [Int] -> String
stateMatrixToMem l = intersperse ',' (concat $ map show l)

-- packs the score to length of 3 string
showLen2 :: Int -> String 
showLen2 x | length ( show x ) == 2 = "0" ++ (show x)
           | length ( show x ) == 1 = "00" ++ (show x)
           | otherwise = show x

-- converting the game score to memory
scoreToMem :: [Int] -> String
scoreToMem [s1, s2] = ";" ++ showLen2 s1 ++ ";" ++ showLen2 s2
scoreToMem _ = undefined -- To ensure exhaustive pattern matching (only necessary on server - but it should never reach this case)

-- gets the amount of chars specified and places into a list
thisManyDig :: Int -> P.Parser [Char]
thisManyDig n = sequence $ replicate n P.digit

-- arg 'a' removes from its context the matrix portion of the string (delimited by ',')
-- then the score portion of the memory is delimited by ';' with length of 3 digs
parsePMem :: P.Parser [[Int]]
parsePMem = do 
  a <- P.sepBy P.digit (P.is ',')
  _ <- P.is ';'
  s1 <- thisManyDig 3
  _ <- P.is ';'
  s2 <- thisManyDig 3
  return [map (read . (:"")) a :: [Int], [read s1::Int, read s2::Int]]

-- master function that brings all the parser combinator elements together to return the list of list ADT
parseMem :: String -> [[Int]]
parseMem str = fst $ removeJust $ P.parse parsePMem str

-- Initialises memory to undefined value: 9 (see report for what the values represent)
initialString :: Int -> String
initialString n = intersperse ',' $ take (n+1) $ concat["9" | _ <- [0..n-1]]

removeJust :: Maybe a -> a
removeJust (Just a) = a
removeJust _ = undefined -- To ensure exhaustive pattern matching (only necessary on server - but it should never reach this case)

-- depricated
convertMatrixToProb :: Maybe Int -> Int -> Float
convertMatrixToProb item numberOfUnknownCards   
  | item == Nothing = (fromIntegral (1 `choose` 1))/(fromIntegral (numberOfUnknownCards `choose` 1))
  | otherwise = fromIntegral $ removeJust item

nextSeed :: Int -> Int
nextSeed priorSeed = (p1 * priorSeed + p2) `mod` n
  where 
    p1 = 1664525
    p2 = 1013904223
    n = 4294967296

-- Generate pseudorandom number between lower and upper.
genRandRange :: Int -> Int -> Int -> Int
genRandRange lower upper seed = seed `mod` (upper - lower + 1) + lower

-- generates a single random number with the first item being the number and then next item being a recommended seed
singleRand :: Int -> Int -> (Int, Int)
singleRand len internal = (n, seed)
  where seed = nextSeed internal
        n = genRandRange 0 len seed

cardDraws :: Int -> Int -> Int -> ([Int], Int)
cardDraws _ 0 internal = ([], internal)
cardDraws len n internal = (draw:draws, finalInternal)
  where (draw, internalNext) = singleRand len internal
        (draws, finalInternal) = cardDraws len (n-1) internalNext 

-- unknown cards are represented by 9s in the card memory matrix
getListOfUnknownCards :: [Int] -> [Int]
getListOfUnknownCards matrix = catMaybes $ zipWith (\idx ele -> if ele == 9 then Just idx else Nothing) [0..] matrix

-- Isolating Deadwood from given meld hand
getListOfDeadwoods :: [Meld] -> [Int]
getListOfDeadwoods hand = map (indexMatrixByCard) (map (stripDeadwood) (retDeadwood hand))

-- A hand of ten is picked randomly from the unknown + deadwood cards then removing any duplicate randomly sampled cards
randDraw :: Int -> [Int] -> ([Int], Int)
randDraw seed cardsToSample = (map (\ x -> cardsToSample !! x) (nub randL), nSeed)
  where
    (randL, nSeed) = cardDraws((length cardsToSample) - 1) 10 seed

-- first inverting the elems of list making the maximum value the minimal value etc.
invertFreqCount :: [Int] -> [Int]
invertFreqCount deadwoodFrequencyCount = map (\x -> ((maximum deadwoodFrequencyCount) - x) + 1) deadwoodFrequencyCount

lossFunction :: Int -> Int -> Int
lossFunction cardIdx invFr = (invFr * (cardIdx `mod` 13))

-- Monte-Carlo sampling/simulation: (see report for further detailing of its machinations)
doRepeatedSampling :: Int -> Int -> [Int] -> [Meld] -> (Card, Int)
doRepeatedSampling numberOfRepeatedSamps seedS matrix handM = 
  (idxToCard (deadwoodCardsInHand !! (snd $ maximumValIdx (zipWith (lossFunction) deadwoodCardsInHand invFreqCount))), nSeed) -- After having done the sampling the loss function is used and
  -- the recommended card to drop is returned
  where
    invFreqCount :: [Int]
    invFreqCount = invertFreqCount deadwoodFrequencyCount
    unknownCards :: [Int]
    unknownCards = getListOfUnknownCards matrix
    deadwoodCardsInHand :: [Int]
    deadwoodCardsInHand = getListOfDeadwoods handM
    cardsToSample :: [Int]
    cardsToSample = unknownCards ++ deadwoodCardsInHand
    -- 10667 is the maximum (arbitrary) number the random values go to (magic numbers have to be set somewhere :) 
    (listOfSampleStartSeeds, nSeed) = cardDraws 10667 numberOfRepeatedSamps seedS
    totalDeadwoodInSampleAndHand :: [Int]
    totalDeadwoodInSampleAndHand = concat $ map (deadwoodInSampleAndHand) (listOfSampleStartSeeds)
    -- given a sample which cards of those are in the orignal cards considered to be dropped
    deadwoodInSampleAndHand :: Int -> [Int]
    deadwoodInSampleAndHand s = 
      deadwoodCardsInHand `intersect` (map (indexMatrixByCard) (deMeld $ retNDeadwood $ makeMelds' $ map (idxToCard) (fst $ randDraw s cardsToSample)))
    noOfOcc :: Int -> Int
    noOfOcc cardIdx = length $ filter (\x -> x == cardIdx) totalDeadwoodInSampleAndHand
    -- frequency count matrix of cards in consideration to be dropped
    deadwoodFrequencyCount :: [Int]
    deadwoodFrequencyCount = map (noOfOcc) deadwoodCardsInHand


-- Which card to throw, and whether to knock
playCard :: Card
  -> (Score, Score)
  -> String
  -> [Card]
  -> (Action, String)
playCard lastPCard score mem hand  
  | not (isScoreDelta score memScore) && handScore newHandWOdropCard <= 10 && length (retDeadwood (makeMelds' newHandWOdropCard)) == 0
    =(Action Gin cardToDrop, (stateMatrixToMem currMatrix) ++ (scoreToMem $ detuplify score)) -- In case of GIN 

  | not (isScoreDelta score memScore) && ((handScore newHandWOdropCard) <= 10 && 
    (((handScore opponentsHand) > (handScore newHandWOdropCard) && (length opponentsHand >= 7)) || (getHandScoreIgnoringMelds newHandWOdropCard < 40))) 
    = (Action Knock cardToDrop, (stateMatrixToMem currMatrix) ++ (scoreToMem $ detuplify score)) -- In case of KNOCK

  | otherwise = (Action Drop cardToDrop, (stateMatrixToMem currMatrix) ++ (scoreToMem $ detuplify score)) -- In case of DROP
  where 
    memMatrix:: [Int]
    memScore:: [Int]
    [memMatrix, memScore] = parseMem mem
    deadwoodOnTurn:: [Meld]
    deadwoodOnTurn = retDeadwood $ makeMelds' (hand ++ [lastPCard])
    newHandWOdropCard :: [Card]
    newHandWOdropCard = ([lastPCard] ++ (hand \\ [cardToDrop]))
    tempCardtoDrop :: Card
    -- source of entropy (number of deadwood on given turn)
    (tempCardtoDrop, _) = doRepeatedSampling 600 (length deadwoodOnTurn) currMatrixB4CardToDropAdded (makeMelds' (hand ++ [lastPCard])) 
      -- 600 samples of this Monte-Carlo simulation
    cardToDrop:: Card
    cardToDrop 
      | length (deadwoodOnTurn) >= 1 && tempCardtoDrop /= lastPCard = tempCardtoDrop
      | otherwise = stripDeadwood $ head $ retDeadwood $ makeMeld9 $ hand 
    currMatrixB4CardToDropAdded:: [Int]
    currMatrixB4CardToDropAdded = updateFirstInstanceOfElement 0 3 $ doHandUpdate [lastPCard] memMatrix
    currMatrix:: [Int]
    currMatrix = updateCardsToMatrix 3 [cardToDrop] currMatrixB4CardToDropAdded
    opponentsHand:: [Card]
    opponentsHand = listOfIdxToCards 2 currMatrix

-- untilsed for the flattened matrix. Indexes represented their enumerated value (this converts enumerated val to Card instance)
idxToCard :: Int -> Card
idxToCard x = (Card (toEnum (x `div` 13)::Suit) (toEnum (x `mod` 13)::Rank))

-- function return cards with specified value in matrix
listOfIdxToCards :: Int -> [Int] -> [Card]
listOfIdxToCards repVal matrix = map (idxToCard) $ elemIndices repVal matrix

isDeadwood :: Meld -> Bool
isDeadwood (Deadwood _) = True
isDeadwood _ = False

stripDeadwood :: Meld -> Card
stripDeadwood (Deadwood a) = a
stripDeadwood _ = undefined -- To ensure exhaustive pattern matching (only necessary on server - but it should never reach this case)

retDeadwood :: [Meld] -> [Meld]
retDeadwood hand = filter isDeadwood hand

retNDeadwood :: [Meld] -> [Meld]
retNDeadwood hand = filter (\x -> not (isDeadwood x)) hand

-- This function makes melds regardless of hand size
makeMelds :: (Score, Score)
  -> String
  -> [Card]
  -> [Meld]
makeMelds _ _ cards = makeMelds' cards

-- Auxiliary function without the omitted arguments in the original function (makes the best possible meld irrespective of game state)
makeMelds' :: [Card] -> [Meld]     
makeMelds' cards = fillMeldWithDeadwood cards $ getBestMeld $ removeIllegalMelds $ meldCombinations $ (makeSets cards) ++ (makeStraights cards)

-- This function makes the best of 10 cards but only returns melds of size 9
makeMeld9 :: [Card] -> [Meld]
makeMeld9 cards = fillMeldWithDeadwood cards $ getBestMeld $ map (makeMelds') (map dropOne (doSplit cards))

-- splits a list of cards to a list of tuple card (tuples are created based on adjacency in the input list)
doSplit :: [Card] -> [([Card], [Card])]
doSplit cards = map (`splitAt` cards) [1..9]

-- given that doSplit creates duplicate Cards inbetween tuples dropOne removes these duplicates
dropOne :: ([Card], [Card]) -> [Card]
dropOne (he, ta) = (init he) ++ ta

-- semi-redundant function as a simlar function exists in Rules.hs but didn't rely on the function as the points system underwent changes as I was creating this
rankToNumber :: Card -> Int
rankToNumber (Card _ r) | fromEnum r >= 10 = 10
                        | otherwise = (fromEnum r) + 1

-- given a list of sets or straights creates all the possible combinations of them
meldCombinations :: [a] -> [[a]]
meldCombinations = filter (not.null) . subsequences

-- gets score hand given a meld (counting total gross points inclusive of those cards which fit into sets or straights)
getMeldScore :: [Meld] -> Int
getMeldScore l = foldl (+) 0 $ map rankToNumber $ deMeld l

-- gets score of hand (counting total gross points inclusive of those cards which fit into sets or straights) - used for probabilistic calculations
getHandScoreIgnoringMelds :: [Card] -> Int
getHandScoreIgnoringMelds l = foldl (+) 0 $ map rankToNumber l

getMeldScores :: [[Meld]] -> [Int]
getMeldScores = map getMeldScore

stripMeld :: Meld -> [Card]
stripMeld (Deadwood x) = [x]
stripMeld (Straight3 w y z) = [w, y, z]
stripMeld (Straight4 v w y z) = [v, w, y, z]
stripMeld (Straight5 u v w y z) = [u, v, w, y, z]
stripMeld (Set3 w y z) = [w, y, z]
stripMeld (Set4 v w y z) = [v, w, y, z]

-- removes illegal melds (with duplicates) and returns only those melds with mutually exclusive elements
removeIllegalMelds :: [[Meld]] -> [[Meld]]
removeIllegalMelds lst = catMaybes $ zipWith (\x y -> if not y then Just x else Nothing) lst (isDupCardsListOfLists $ deMeldListofMelds lst)

pairs :: [a] -> [(a, a)]
pairs rest = zip rest (tail rest)

isDupCardsListOfLists :: [[Card]] -> [Bool]
isDupCardsListOfLists lst = map (foldl (\x (a,b) -> if x then True else a == b) False) (map pairs (map sortCards lst))

-- given a list of melds strips them of the data type and just returns the given cards
deMeld :: [Meld] -> [Card]
deMeld (x:rest) = stripMeld x ++ deMeld rest
deMeld _ = []

deMeldListofMelds :: [[Meld]] -> [[Card]]
deMeldListofMelds = map (deMeld)

-- After achieving the maximum points that can be fitted into Straights and/or Sets, Deadwood fills in the rest
fillMeldWithDeadwood :: [Card] -> [Meld] -> [Meld]
fillMeldWithDeadwood cardl meldl = meldl ++ (map (Deadwood) (cardl \\ (deMeld meldl)))

maximumValIdx :: [Int] -> (Int, Int)
maximumValIdx l = maximumBy (comparing fst) (zip l [0..])

-- given a list of melds (without deadwood) returns the highest score meld (this means returning the melds that fit the greatest number of points in to straights or sets)
getBestMeld :: [[Meld]] -> [Meld]
getBestMeld [] = []
getBestMeld melds = melds !! (snd $ maximumValIdx (getMeldScores melds))

onlySuit :: Card -> Suit
onlySuit (Card s _) = s

onlyRank :: Card -> Rank
onlyRank (Card _ r) = r

makeStraights :: [Card] -> [Meld]
makeStraights l = makeStraights' $ sortBy compare l

-- Card list must be sorted on input (and of length 10 or 11)
-- Maximises the Straights of a hand
makeStraights' :: [Card] -> [Meld]
makeStraights' (k:w:x:y:z:rest) 
                | onlySuit k == onlySuit z && fromEnum (onlyRank k) == (fromEnum $ onlyRank z) - 4 = 
                  (Straight5 k w x y z):makeStraights' (w:x:y:z:rest)
                | onlySuit k == onlySuit y && fromEnum (onlyRank k) == (fromEnum $ onlyRank y) - 3 = 
                  (Straight4 k w x y):makeStraights' (w:x:y:z:rest)
                | onlySuit k == onlySuit x && fromEnum (onlyRank k) == (fromEnum $ onlyRank x) - 2 = 
                  (Straight3 k w x):makeStraights' (w:x:y:z:rest)
                | otherwise = makeStraights' (w:x:y:z:rest)
makeStraights' (w:x:y:z:rest) 
                | onlySuit w == onlySuit z && fromEnum (onlyRank w) == (fromEnum $ onlyRank z) - 3 = 
                  (Straight4 w x y z):makeStraights' (x:y:z:rest)
                | onlySuit w == onlySuit y && fromEnum (onlyRank w) == (fromEnum $ onlyRank y) - 2 = 
                  (Straight3 w x y):makeStraights' (x:y:z:rest)
                | otherwise = makeStraights' (x:y:z:rest)
makeStraights' (x:y:z:rest) 
                | onlySuit x == onlySuit z && fromEnum (onlyRank x) == (fromEnum $ onlyRank z) - 2 = 
                  (Straight3 x y z):makeStraights' (y:z:rest)
                | otherwise = makeStraights' (y:z:rest)
makeStraights' _ = []

isHandEqualRank :: [Card] -> Bool
isHandEqualRank h = and $ map ((onlyRank (head h) ==) . onlyRank) h

compareRankFirst :: Card -> Card -> Ordering
compareRankFirst (Card _ r1) (Card _ r2) = compare r1 r2

makeSets :: [Card] -> [Meld]
makeSets l = makeSets' $ sortBy compareRankFirst l

-- Card list must be sorted on input (and of length 10 or 11)
-- Maximises the Sets of a hand
makeSets' :: [Card] -> [Meld]
makeSets' (w:x:y:z:rest) 
                | isHandEqualRank ([w, x, y, z]) = 
                  (Set3 z y x):(Set3 w z y):(Set3 w x z):(Set3 w x y):(Set4 w x y z):makeSets' (rest)
                | isHandEqualRank ([w, x, y]) = (Set3 w x y):makeSets' (x:y:z:rest)
                | otherwise = makeSets' (x:y:z:rest)
makeSets' (x:y:z:rest) 
                | isHandEqualRank ([x, y, z]) = (Set3 x y z):makeSets' (y:z:rest)
                | otherwise = makeSets' (y:z:rest)
makeSets' _ = []

sortCards :: [Card] -> [Card]
sortCards = sortBy compare

-- For combinatorial calculations
choose :: Int -> Int -> Int
choose _ 0 = 1
choose 0 _ = 0
choose n k = choose (n-1) (k-1) * n `div` k

