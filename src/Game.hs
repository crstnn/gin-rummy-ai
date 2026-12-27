-- | The rules: dealing, turns, checking moves and scoring.
module Game (End (..), playGame, playHand, settle, checkMelds, points) where

import Cards
import Control.Monad (unless)
import Data.List (delete, find, sort, (\\))
import Data.Word (Word64)
import Dice
import Rummy

data End = WonByGin | WonByKnock | Undercut | StockRanOut
  deriving (Eq, Show)

data Seat = Seat { player :: Player, hand :: [Card], memory :: Maybe String, total :: Score }

-- | Play hands until somebody has 100 points, taking turns to go first.
playGame :: Player -> Player -> Word64 -> Either String ((Score, Score), [End])
playGame a b seed = go (even seed) (0, 0) [] (seeds seed)
  where
    go _ now ends [] = Right (now, reverse ends)
    go aFirst (x, y) ends (s : rest)
      | max x y >= 100 = Right ((x, y), reverse ends)
      | aFirst = do ((p, q), e) <- playHand a b (x, y) s
                    go False (x + p, y + q) (e : ends) rest
      | otherwise = do ((q, p), e) <- playHand b a (y, x) s
                       go True (x + p, y + q) (e : ends) rest

-- | Play one hand. Gives the points won by the first and second player.
playHand :: Player -> Player -> (Score, Score) -> Word64 -> Either String ((Score, Score), End)
playHand a b (x, y) seed = turn (Seat a one Nothing x) (Seat b two Nothing y) Nothing stock [up]
  where
    shuffled = shuffle seed fullDeck
    (one, rest) = splitAt 10 shuffled
    (two, rest') = splitAt 10 rest
    (up, stock) = (head rest', tail rest')

turn :: Seat -> Seat -> Maybe Draw -> [Card] -> [Card] -> Either String ((Score, Score), End)
turn me them lastDraw stock pile = case (stock, pile) of
  (new : stock', top : under)
    | length stock <= 2 -> Right ((0, 0), StockRanOut)
    | otherwise -> do
        let scores = (total me, total them)
            (from, remembered) = pick (player me) top scores (memory me) lastDraw (hand me)
            (drawn, stock'', pile') = case from of
              Stock -> (new, stock', pile)
              Discard -> (top, stock, under)
            (Action act thrown, remembered') = play (player me) drawn scores remembered (hand me)
            kept = delete thrown (drawn : hand me)
            me' = me { hand = kept, memory = Just remembered' }
        unless (thrown `elem` drawn : hand me) $ illegal "threw a card it doesn't have"
        unless (from == Stock || thrown /= drawn) $ illegal "put back the card it just took"
        case act of
          Drop -> swap <$> turn them me' (Just from) stock'' (thrown : pile')
          _ -> settle act (name (player me), chosen me') (name (player them), chosen them)
  _ -> illegal "ran out of cards"
  where
    illegal why = Left (name (player me) ++ " " ++ why)
    chosen s = (hand s, meld (player s) (total s, 0) (maybe "" id (memory s)) (hand s))
    swap ((p, q), e) = ((q, p), e)

type Shown = (String, ([Card], [Meld]))

-- | Points for the player who knocked and the other one. Gin and undercuts are
-- worth 25 extra, and cards can be laid off unless it was gin.
settle :: Act -> Shown -> Shown -> Either String ((Score, Score), End)
settle act (who, (cards, melds)) (who', (cards', melds')) = do
  unless (checkMelds cards melds) $ Left (who ++ " laid down bad melds")
  unless (checkMelds cards' melds') $ Left (who' ++ " laid down bad melds")
  unless (mine <= if act == Gin then 0 else 10) $ Left (who ++ " called with too many points")
  Right result
  where
    mine = points (loose melds)
    theirs = points (layOff [meldCards m | m <- melds, not (isLoose m)] (loose melds'))
    result
      | mine == 0 = ((25 + points (loose melds'), 0), WonByGin)
      | theirs <= mine = ((0, 25 + mine - theirs), Undercut)
      | otherwise = ((theirs - mine, 0), WonByKnock)

points :: [Card] -> Score
points cards = sum [min 10 (fromEnum r + 1) | Card _ r <- cards]

isLoose :: Meld -> Bool
isLoose (Deadwood _) = True
isLoose _ = False

loose :: [Meld] -> [Card]
loose melds = concatMap meldCards (filter isLoose melds)

meldCards :: Meld -> [Card]
meldCards m = case m of
  Deadwood a -> [a]
  Set3 a b c -> [a, b, c]
  Set4 a b c d -> [a, b, c, d]
  Straight3 a b c -> [a, b, c]
  Straight4 a b c d -> [a, b, c, d]
  Straight5 a b c d e -> [a, b, c, d, e]

-- | Does this use every card in the hand once, in real sets and runs?
checkMelds :: [Card] -> [Meld] -> Bool
checkMelds cards melds = sort (concatMap meldCards melds) == sort cards && all ok melds
  where
    ok m = isLoose m || (if isSet m then sameRank else inOrder) (meldCards m)
    isSet Set3 {} = True
    isSet Set4 {} = True
    isSet _ = False

sameRank, inOrder :: [Card] -> Bool
sameRank cards = and [r == r' | Card _ r <- cards, Card _ r' <- cards]
inOrder cards = and (zipWith next sorted (drop 1 sorted))
  where sorted = sort cards
        next (Card s r) (Card s' r') = s == s' && fromEnum r + 1 == fromEnum r'

-- | Add loose cards to the other player's melds. Gives what's still loose.
layOff :: [[Card]] -> [Card] -> [Card]
layOff table cards = case find fits [(m, c) | m <- table, c <- cards] of
  Nothing -> cards
  Just (m, c) -> layOff ((c : m) : (table \\ [m])) (delete c cards)
  where fits (m, c) = sameRank (c : m) || inOrder (c : m)
