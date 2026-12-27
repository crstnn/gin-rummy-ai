-- | Seeded shuffling (SplitMix64), so any game can be played again.
module Dice (seeds, shuffle) where

import Data.Bits (shiftR, xor)
import Data.List (sortOn)
import Data.Word (Word64)

seeds :: Word64 -> [Word64]
seeds s = (c `xor` (c `shiftR` 31)) : seeds s'
  where
    s' = s + 0x9e3779b97f4a7c15
    b = (s' `xor` (s' `shiftR` 30)) * 0xbf58476d1ce4e5b9
    c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb

shuffle :: Word64 -> [a] -> [a]
shuffle s = map snd . sortOn fst . zip (seeds s)
