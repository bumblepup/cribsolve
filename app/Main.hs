module Main (main) where

import Deck
import Tree

main :: IO ()
main = do
    s1 <- map read . words <$> getline
    s2 <- map read . words <$> getline
    s3 <- map read . words <$> getline
    s4 <- map read . words <$> getline
    let (s, t) = solve $ Board [] s1 s2 s3 s4
    printLn t
    putStrLn . unwords . map (show . extract) $ s

extract :: Board -> Card
extract (Board {sd = (c:_)}) = c