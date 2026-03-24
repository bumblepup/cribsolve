cribsolve
---------

#### **NOTE: WORK IN PROGRESS**
_The code isn't complete yet, don't expect it to run_

This is a solver for Cribbage Solitaire, as it appears in the Zachtronics
games, _Möbius Front '83_ and _The Zachtronics Solitaire Collection._

In Cribbage Solitaire, a 52 card deck is dealt into 4 stacks of 13. All cards
are visible for the duration, but only the top card of each stack is
accessible.

The goal is to select all 52 cards in an optimal order. Each permutation of
cards has a particular score. The goal of this project, then, is to find the
permutations that maximize that score.

To draw 52 cards from 4 piles, there are at maximum `4^52` = like 20 nonillion
permutations, which is ... far too many to calculate. But with some clever
thinking, we can reduce it:
- Exhausting a pile disallows further draws from that pile
- The order of the piles does not matter
- Suits do not matter
- We can memoize the scores of partial boards (dynamic programming)
- If we draw the same stack of cards in multiple permutations, all but the
  highest scoring can be eliminated

_TODO_
