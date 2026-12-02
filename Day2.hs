module Main (main) where
import Data.List (maximum, minimum, elemIndices, elemIndex)
import qualified Data.Map as Map
import Data.Maybe (fromJust)
import System.IO
   
main = do  
    contents <- readFile "input.txt"
    putStrLn $ analyze contents

analyze :: String -> String
analyze s = show $ count ("r" ++ s) (Map.fromList $ zip pairs dist) 0
                where pairs = [(a, b) | a <- "roygbv", b <- "roygbv"]
                      dist = map (\(a, b) -> helper a b) pairs

helper :: Char -> Char -> Int                      
helper a b | a == b = maximum(elemIndices b "roygbvroygbv") - minimum(elemIndices a "roygbvroygbv")
           | d < 0 = maximum(elemIndices b "roygbvroygbv") - minimum(elemIndices a "roygbvroygbv")
           | otherwise = d
                where d = fromJust(elemIndex b "roygbvroygbv") - fromJust(elemIndex a "roygbvroygbv")

count :: String -> Map.Map (Char, Char) Int -> Int -> Int                
count [a] m acc = acc
count (a : b : xs) m acc = count (b : xs) m (acc + m Map.!(a, b))
