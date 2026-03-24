module Deck
    ( Rank(..)
    , Suit(..)
    , Card(..)
    , Board(..)
    ) where
    
import Tree (Tree(..))
import Data.Maybe (catMaybes)
import Data.List (group, inits, sort)

class Total d where
    total :: d -> Int

data Rank
    = RA  | R2 | R3
    | R4  | R5 | R6
    | R7  | R8 | R9
    | R10 | RJ | RQ | RK
    deriving (Eq, Ord, Enum)

instance Total Rank where
    total = ranktotal

instance Read Rank where
    readsPrec = rankreadsprec

instance Show Rank where
    showsPrec = rankshowsprec

ranktotal :: Rank -> Int
ranktotal RA = 1
ranktotal R2 = 2
ranktotal R3 = 3
ranktotal R4 = 4
ranktotal R5 = 5
ranktotal R6 = 6
ranktotal R7 = 7
ranktotal R8 = 8
ranktotal R9 = 9
ranktotal _ = 10

rankreadsprec :: Int -> String -> [(Rank, String)]
rankreadsprec _ ('A':s) = [(RA, s)]
rankreadsprec _ ('2':s) = [(R2, s)]
rankreadsprec _ ('3':s) = [(R3, s)]
rankreadsprec _ ('4':s) = [(R4, s)]
rankreadsprec _ ('5':s) = [(R5, s)]
rankreadsprec _ ('6':s) = [(R6, s)]
rankreadsprec _ ('7':s) = [(R7, s)]
rankreadsprec _ ('8':s) = [(R8, s)]
rankreadsprec _ ('9':s) = [(R9, s)]
rankreadsprec _ ('1':'0':s) = [(R10, s)]
rankreadsprec _ ('J':s) = [(RJ, s)]
rankreadsprec _ ('Q':s) = [(RQ, s)]
rankreadsprec _ ('K':s) = [(RK, s)]
rankreadsprec _ _ = []

rankshowsprec :: Int -> Rank -> String -> String
rankshowsprec _ RA s = 'A':s
rankshowsprec _ R2 s = '2':s
rankshowsprec _ R3 s = '3':s
rankshowsprec _ R4 s = '4':s
rankshowsprec _ R5 s = '5':s
rankshowsprec _ R6 s = '6':s
rankshowsprec _ R7 s = '7':s
rankshowsprec _ R8 s = '8':s
rankshowsprec _ R9 s = '9':s
rankshowsprec _ R10 s = '1':'0':s
rankshowsprec _ RJ s = 'J':s
rankshowsprec _ RQ s = 'Q':s
rankshowsprec _ RK s = 'K':s

data Suit = Club | Diamond | Heart | Spade deriving Eq

instance Read Suit where
    readsPrec = suitreadsprec

instance Show Suit where
    showsPrec = suitshowsprec

suitreadsprec :: Int -> String -> [(Suit, String)]
suitreadsprec _ ('c':s) = [(Club, s)]
suitreadsprec _ ('d':s) = [(Diamond, s)]
suitreadsprec _ ('h':s) = [(Heart, s)]
suitreadsprec _ ('s':s) = [(Spade, s)]
suitreadsprec _ _ = []

suitshowsprec :: Int -> Suit -> String -> String
suitshowsprec _ Club s = 'c':s
suitshowsprec _ Diamond s = 'd':s
suitshowsprec _ Heart s = 'h':s
suitshowsprec _ Spade s = 's':s

data Card = Card {cr :: Rank, cs :: Suit} deriving Eq

instance Total Card where
    total = total . cr

instance Read Card where
    readsPrec = cardreadsprec

instance Show Card where
    showsPrec = cardshowsprec

cardreadsprec :: Int -> String -> [(Card, String)]
cardreadsprec _ ss = do
    (r, ss') <- reads ss
    (s, ss'') <- reads ss'
    return (Card r s, ss'')

cardshowsprec :: Int -> Card -> String -> String
cardshowsprec _ (Card r s) = shows s . shows r

data Board = Board
    { sd :: [Card]
    , s1 :: [Card]
    , s2 :: [Card]
    , s3 :: [Card]
    , s4 :: [Card]
    } deriving Eq

instance Total Board where
    total (Board {sd = sd'}) = sum $ map total sd'

instance Tree Board where
    moves = movelist

movelist :: Board -> [(Board, Int)]
movelist (Board _ [] [] [] []) = []
movelist s = f $ move s
    where f [] = move $ s {sd = []}
          f s' = s'

move :: Board -> [(Board, Int)]
move = map f . filter ((<= 31) . total) . trymoves
    where f s = (s, movescore s)

movescore :: Board -> Int
movescore s@(Board {sd = sd'}) = totalscore s + setscore sd' + runscore sd'

totalscore :: Board -> Int
totalscore (Board {sd = [Card RJ _]}) = 2
totalscore s = case total s of
    15 -> 2
    31 -> 2
    _ -> 0

setscore :: [Card] -> Int
setscore s = case setsize s of
    2 -> 2
    3 -> 6
    4 -> 12
    _ -> 0

runscore :: [Card] -> Int
runscore s = let r = runsize s in if r `elem` [3..7] then r else 0

setsize :: [Card] -> Int
setsize [] = 0
setsize s = length . head . group . map cr $ s

runsize :: [Card] -> Int
runsize = length . last' . filter isrun . map sort . take 5 . drop 3 . inits . map cr

last' :: [[a]] -> [a]
last' [] = []
last' xs = last xs

isrun :: [Rank] -> Bool
isrun [] = False
isrun q@(r:_) = q == [r..last q]

trymoves :: Board -> [Board]
trymoves s = catMaybes [move1 s, move2 s, move3 s, move4 s]

move1, move2, move3, move4 :: Board -> Maybe Board
move1 (Board {s1 = []}) = Nothing
move1 s@(Board {s1 = sc:s1'}) = Just $ s {sd = sc:sd s, s1 = s1'}
move2 (Board {s2 = []}) = Nothing
move2 s@(Board {s2 = sc:s2'}) = Just $ s {sd = sc:sd s, s2 = s2'}
move3 (Board {s3 = []}) = Nothing
move3 s@(Board {s3 = sc:s3'}) = Just $ s {sd = sc:sd s, s3 = s3'}
move4 (Board {s4 = []}) = Nothing
move4 s@(Board {s4 = sc:s4'}) = Just $ s {sd = sc:sd s, s4 = s4'}