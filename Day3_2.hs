module Main (main) where

import qualified Data.Set as Set

main :: IO ()
main = do
    contents <- lines <$> readFile "input.txt"
    print $ analyze contents

-- Solution by Gemini, O(N^2*logN)
analyze :: [String] -> Int
analyze grid = countSquares `div` 2
  where
    pts = [ (r, c) 
          | (r, row) <- zip [0..] grid
          , (c, '#') <- zip [0..] row 
          ]
    ptSet = Set.fromList pts

    countSquares = length
        [ ()
        | p1@(a, b) <- pts
        , p2@(g, h) <- pts
        , p1 < p2
        , let sumX = a + g
              sumY = b + h
              dx   = g - a
              dy   = h - b
        , even (sumX - dy) && even (sumY + dx)
        , let c = ((sumX - dy) `div` 2, (sumY + dx) `div` 2)
              d = ((sumX + dy) `div` 2, (sumY - dx) `div` 2)
        , Set.member c ptSet && Set.member d ptSet
        ]


{-
-- O(N^4) solution
module Main (main) where
import Data.Functor ((<$>))
import Data.List
import qualified Data.Map as Map
import Data.List
import Data.Maybe
import System.IO
                  
main = do  
    contents <- lines <$> readFile "input.txt"
    putStrLn $ analyze contents

analyze :: [String] -> String
analyze s = show $ length cand -- (Map.size $ Map.filter (/= []) ans) `div` 2
                                where x = helper s 0 []
                                      cand = [[(a, b), (g, h)] | (a, b) <- x, (g, h) <- x, (a, b) < (g, h)]
                                      ans = count cand cand (Map.fromList [])
                                
helper [] _ acc = acc
helper (x : xs) i acc = helper xs (i + 1) (acc ++ acc')
                             where acc' = map (\(a, b, c) -> (b, c)) $ filter (\(a, b, c) -> a == '#') $ zip3 x (repeat i) [0 .. (length x - 1)]
                             
dist (a, b) (c, d) = (a - c)^2 + (b - d)^2        

count [] _ acc = acc
count ([(a, b),(g, h)] : xs) cand acc | Map.lookup [(a, b),(g, h)] acc /= Nothing = count xs cand acc
                                      | otherwise = count xs cand (Map.insert acc' [(a, b),(g, h)] (Map.insert [(a, b),(g, h)] acc' acc))
                                        where p = find (\[(c,d),(e,f)] -> dist (a,b) (c,d) == dist (a, b) (e, f) &&
                                                                                  (e - a) * (h - d) == (g - c) * (f - b) &&
                                                                                  (c - a) * (h - f) == (g - e) * (d - b) &&
                                                                                  (e - a) * (c - a) + (f - b) * (d - b) == 0) cand
                                              acc' | p == Nothing = []
                                                   | otherwise = fromJust p
-}
