-- Solution by Gemini
module Main (main) where

import qualified Data.Set as Set

main :: IO ()
main = do
    contents <- lines <$> readFile "input.txt"
    print $ analyze contents

analyze :: [String] -> Int
analyze grid = length
    [ ()
    | (a, b) <- pts
    , d <- [1 .. size - 1]
    , Set.member (a, b + d) ptSet
    , Set.member (a + d, b + d) ptSet
    , Set.member (a + d, b) ptSet
    ]
  where
    size  = length grid
    pts   = [ (r, c) | (r, row) <- zip [0..] grid, (c, '#') <- zip [0..] row ]
    ptSet = Set.fromList pts

{-
-- slow solution
module Main (main) where
import Data.Functor ((<$>))
import Data.List
import System.IO
   
main = do  
    contents <- lines <$> readFile "input.txt"
    putStrLn $ analyze contents

analyze :: [String] -> String
analyze s = show $ length $ nub $ [(a, b, d) | (a, b) <- x, d <- [1 .. (length s - 1)], (a, b + d) `elem` x, (a + d, b + d) `elem` x, (a + d, b) `elem` x]
                                where x = helper s 0 []
                                
helper [] _ acc = acc
helper (x : xs) i acc = helper xs (i + 1) (acc ++ acc')
                             where acc' = map (\(a, b, c) -> (b, c)) $ filter (\(a, b, c) -> a == '#') $ zip3 x (repeat i) [0 .. (length x - 1)]
-}
