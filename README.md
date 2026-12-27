# Gin Rummy AI
A Gin Rummy player in Haskell, which utilises Monte Carlo sampling to decide which card to drop.

I originally wrote the player at university in 2020, where the focus was on the code rather than on
how often it won. I have since come back to improve how it plays: it went from winning 43 to 121 of
the same 200 games.

## How it works
- **Memory**: each of the 52 cards has a state (unknown, in my hand, picked up by the opponent, atop the discard pile or buried in it). The states are saved to a string and parsed back on the next turn.
- **Dropping a card**: 600 times over, it adds random unknown cards to its hand and counts which of its deadwood ends up in a meld. It drops a card with a high rank that rarely does.
- **Drawing**: it takes from the discard pile only if this doesn't add any deadwood points.
- **Knocking**: it waits for a low hand, instead of knocking as soon as it can.

## What I fixed
- The memory was cleared on every turn, as the check for a new game was the wrong way round. The same check meant that it could never knock when the score was 0-0, even with gin.
- Only the longest straight from each card was considered, so some finished hands weren't recognised.
- If the best card to drop was the one just drawn (which it doesn't drop), it dropped its first deadwood card instead of the next best.
- The sampling used completely random hands, and not the hand it was holding.

## Results
Each version played the same 200 games (to 100 points) against a greedy opponent, which keeps the lowest deadwood it can and knocks as soon as possible.
Each row includes the fixes above it.

| Version | Games won |
|---|---|
| Original (2020) | 43 of 200 (22% ± 6) |
| Memory and knocking | 55 of 200 (28% ± 6) |
| Straights and next best card | 93 of 200 (46% ± 7) |
| Sampling | 121 of 200 (60% ± 7) |

(± is a 95% confidence interval)

## Running it
Requires GHC and cabal (there are no other dependencies).
```
cabal run gin-rummy-ai -- <number of games> <seed>
cabal test
```
The same seed always gives the same games. The table uses 100 games from seed 50000 and 100 from seed 50100.

## Files
- [Player.hs](src/Player.hs): the player from 2020, with the above fixes.
- [Greedy.hs](src/Greedy.hs): the greedy opponent.
- [Game.hs](src/Game.hs), [Rummy.hs](src/Rummy.hs) and [Cards.hs](src/Cards.hs): the rules and types.
- [Parser.hs](src/Parser.hs): parser combinators for the player's memory.
- [Dice.hs](src/Dice.hs): seeded shuffling.

Everything other than Player.hs is new, as the original game engine wasn't mine to publish.
