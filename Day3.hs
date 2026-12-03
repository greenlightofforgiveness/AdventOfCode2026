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
