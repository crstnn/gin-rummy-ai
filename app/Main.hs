-- | Play the 2020 player against the simple one, and count the wins.
module Main (main) where

import Data.Word (Word64)
import Game
import Greedy
import qualified Player as P
import Rummy
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)

mine :: Player
mine = Player "mine" P.pickCard P.playCard P.makeMelds

main :: IO ()
main = do
  args <- getArgs
  case mapM readMaybe args :: Maybe [Word64] of
    Just [games, seed] | games > 0 -> either die report (mapM (playGame mine greedy) [seed .. seed + games - 1])
    _ -> die "usage: gin-rummy-ai GAMES SEED"

report :: [((Score, Score), [End])] -> IO ()
report results = do
  let games = length results
      wins = length (filter (uncurry (>) . fst) results)
      share = fromIntegral wins / fromIntegral games :: Double
      count e = length (filter (== e) (concatMap snd results))
  printf "mine %d, greedy %d (%.1f%% +/- %.1f)\n" wins (games - wins) (100 * share)
    (196 * sqrt (share * (1 - share) / fromIntegral games))
  printf "hands: %d gin, %d knocks, %d undercuts, %d ran out\n"
    (count WonByGin) (count WonByKnock) (count Undercut) (count StockRanOut)
