-- | What the game and the players say to each other.
module Rummy where

import Cards

data Meld
  = Deadwood Card
  | Set3 Card Card Card
  | Set4 Card Card Card Card
  | Straight3 Card Card Card
  | Straight4 Card Card Card Card
  | Straight5 Card Card Card Card Card
  deriving (Eq, Show)

data Draw = Stock | Discard
  deriving (Eq, Show)

data Act = Gin | Knock | Drop
  deriving (Eq, Show)

-- | What to do, and the card to throw.
data Action = Action Act Card
  deriving (Eq, Show)

type Score = Int

-- | A player is three functions. The String is its memory: whatever it
-- returns is handed back to it next time, and it is Nothing on a new hand.
data Player = Player
  { name :: String
  , pick :: Card -> (Score, Score) -> Maybe String -> Maybe Draw -> [Card] -> (Draw, String)
  , play :: Card -> (Score, Score) -> String -> [Card] -> (Action, String)
  , meld :: (Score, Score) -> String -> [Card] -> [Meld]
  }
