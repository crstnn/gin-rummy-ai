module Main (main) where

import Cards
import Control.Monad (unless)
import Data.Either (isRight)
import Data.List ((\\))
import Dice
import Game
import Greedy
import Player (handScore, makeMelds, parseMem, pickCard, playCard)
import Rummy
import System.Exit (exitFailure)

hands :: Int -> [[Card]]
hands n = [take n (shuffle s fullDeck) | s <- take 3000 (seeds 11)]

run :: Suit -> Rank -> Rank -> [Card]
run s a b = map (Card s) [a .. b]

three :: Rank -> [Card]
three r = [Card s r | s <- [Spade, Club, Diamond]]

-- | How many cards the player knows about after each of three turns.
known :: [Int]
known = go Nothing [Card Club Six, Card Club Eight, Card Club Ten]
  where
    held = zipWith Card (cycle [Spade, Diamond, Heart]) [Ace, Three, Five, Seven, Nine, Jack, King, Two, Four, Six]
    go _ [] = []
    go mem (up : ups) =
      let (_, m) = pickCard up (12, 30) mem (Stock <$ mem) held
          (_, m') = playCard (Card Club (pred (rankOf up))) (12, 30) m held
      in length (filter (/= 9) (head (parseMem m'))) : go (Just m') ups
    rankOf (Card _ r) = r

checks :: [(String, Bool)]
checks =
  [ ("the best melds are found", all (\h -> handScore h == fewestPoints h) (hands 10 ++ hands 11))
  , ("melds are legal and use every card", all (\h -> checkMelds h (makeMelds (0, 0) "" h)) (hands 10))
  , ("a run of seven is all melded", handScore (run Club Two Eight) == 0)
  , ("a run gives up a card to a set", handScore (run Club Four Seven ++ [Card Spade Seven, Card Heart Seven]) == 0)
  , ("the memory grows through a hand", known == [12, 14, 16])
  , ("gin is called at 0-0", callsGin (0, 0) && callsGin (5, 0))
  , ("laying off cards on a knock",
      settle Knock ("a", ginCards 0) ("b", ([Card Club Seven, Card Heart King], map Deadwood [Card Club Seven, Card Heart King]))
        == Right ((9, 0), WonByKnock))
  , ("no laying off against gin",
      settle Gin ("a", (run Club Four Six, [Straight3 (Card Club Four) (Card Club Five) (Card Club Six)]))
                 ("b", ([Card Club Seven], [Deadwood (Card Club Seven)])) == Right ((32, 0), WonByGin))
  , ("shuffling keeps every card", all (null . (fullDeck \\) . (`shuffle` fullDeck)) (take 50 (seeds 2)))
  , ("whole games are legal", all (isRight . playGame greedy greedy) [1 .. 5] && isRight (playGame mine greedy 1))
  ]
  where
    mine = Player "mine" pickCard playCard makeMelds
    ginCards _ = let cards = run Club Four Six ++ [Card Heart Ace]
                 in (cards, makeMelds (0, 0) "" cards) :: ([Card], [Meld])
    ginHand = run Spade Two Four ++ run Heart Six Eight ++ three Jack ++ [Card Club King]
    callsGin s =
      let (_, m) = pickCard (Card Club Two) s Nothing Nothing ginHand
      in case playCard (Card Spade Five) s m ginHand of
           (Action Gin _, _) -> True
           _ -> False

main :: IO ()
main = do
  let failed = [n | (n, ok) <- checks, not ok]
  mapM_ (putStrLn . ("FAILED: " ++)) failed
  putStrLn (show (length checks - length failed) ++ " of " ++ show (length checks) ++ " passed")
  unless (null failed) exitFailure
