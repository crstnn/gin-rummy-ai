-- | A simple opponent. It keeps the fewest unmatched points, knocks as soon as
-- it can, and remembers nothing.
module Greedy (greedy, fewestPoints) where

import Cards
import Data.List (delete, minimumBy, (\\))
import Data.Ord (comparing)
import Game (points)
import Rummy

greedy :: Player
greedy = Player
  { name = "greedy"
  , pick = \top _ _ _ hand ->
      let swapped = minimum [fewestPoints (top : delete c hand) | c <- hand]
      in (if swapped < fewestPoints hand then Discard else Stock, "")
  , play = \new _ _ hand ->
      let thrown = minimumBy (comparing (\c -> (fewestPoints (new : delete c hand), negate (points [c])))) hand
          left = fewestPoints (new : delete thrown hand)
      in (Action (if left == 0 then Gin else if left <= 10 then Knock else Drop) thrown, "")
  , meld = \_ _ hand -> let (used, left) = best hand in used ++ map Deadwood left
  }

fewestPoints :: [Card] -> Score
fewestPoints = points . snd . best

-- | The melds that leave the fewest points, trying every combination.
best :: [Card] -> ([Meld], [Card])
best hand = go hand (filter ((`within` hand) . fst) allMelds)
  where
    go left [] = ([], left)
    go left ((cards, m) : ms)
      | cards `within` left = minimumBy (comparing (points . snd)) [use, go left ms]
      | otherwise = go left ms
      where use = let (used, end) = go (left \\ cards) ms in (m : used, end)
    within cards left = all (`elem` left) cards

allMelds :: [([Card], Meld)]
allMelds = concatMap runs [minBound ..] ++ concatMap sets [minBound ..]
  where
    runs s = [(m, meldOf m) | len <- [3 .. 5], low <- [0 .. 13 - len]
                            , let m = map (Card s . toEnum) [low .. low + len - 1]]
    sets r = [(m, meldOf m) | m <- let four = [Card s r | s <- [minBound ..]] in four : map (`delete` four) four]
    meldOf m = case m of
      [a, b, c] | rank a == rank b -> Set3 a b c
                | otherwise -> Straight3 a b c
      [a, b, c, d] | rank a == rank b -> Set4 a b c d
                   | otherwise -> Straight4 a b c d
      [a, b, c, d, e] -> Straight5 a b c d e
      _ -> error "melds have three to five cards"
    rank (Card _ r) = r
