-- | Playing cards.
module Cards where

data Suit = Spade | Club | Diamond | Heart
  deriving (Eq, Ord, Enum, Bounded, Show)

data Rank = Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King
  deriving (Eq, Ord, Enum, Bounded, Show)

data Card = Card Suit Rank
  deriving (Eq, Ord, Show)

fullDeck :: [Card]
fullDeck = Card <$> [minBound ..] <*> [minBound ..]
