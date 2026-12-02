module Main (main) where
import Data.List (maximum, minimum, elemIndices, elemIndex)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (sortBy)
import Data.Maybe (fromJust)
import Data.Ord (compare)
import System.IO
   
main = do  
    contents <- readFile "input.txt"
    putStrLn $ analyze1 contents
    putStrLn $ analyze2 contents
                     
analyze1 :: String -> String
analyze1 s = show $ count1 ("r" ++ s) (Map.fromList $ zip pairs dist) 0
                where pairs = [(a, b) | a <- "roygbv", b <- "roygbv"]
                      dist = map (\(a, b) -> helper a b) pairs                      
 
count1 :: String -> Map.Map (Char, Char) Int -> Int -> Int                
count1 [a] m acc = acc
count1 (a : b : xs) m acc = count1 (b : xs) m (acc + m Map.!(a, b))                      
                      
helper :: Char -> Char -> Int                      
helper a b | a == b = maximum(elemIndices b "roygbvroygbv") - minimum(elemIndices a "roygbvroygbv")
           | d < 0 = maximum(elemIndices b "roygbvroygbv") - minimum(elemIndices a "roygbvroygbv")
           | otherwise = d
                where d = fromJust(elemIndex b "roygbvroygbv") - fromJust(elemIndex a "roygbvroygbv")                 

analyze2 :: String -> String
analyze2 s = show $ count2 str m k cur (m Map.! ('r', cur)) 
                where pairs = [(a, b) | a <- "roygbv", b <- "roygbv"]
                      dist = map (\(a, b) -> helper a b) pairs
                      m = Map.fromList $ zip pairs dist
                      str = Map.fromListWith (+) $ zip s (repeat 1)
                      k = Set.fromList $ Map.keys str
                      cur = findMaxDist m 'r' (Map.keys str)

count2 :: Map.Map Char Int -> Map.Map (Char, Char) Int -> Set.Set Char -> Char -> Int -> Int                
count2 str m k prev acc | Set.size k == 1 = acc + (str Map.! prev - 1) * (m Map.! (prev, prev))
                        | otherwise = count2 str m (Set.delete prev k) now (acc + (str Map.! prev - 1) * (m Map.! (prev, prev)) + (m Map.! (prev, now)))
                                where now = findMaxDist m prev (Set.toList (Set.delete prev k))

findMaxDist :: Map.Map (Char, Char) Int -> Char -> [Char] -> Char                             
findMaxDist m prev k = fst $ (sortBy (\(_, a) (_, b) -> compare b a) $ map (\k -> (k, m Map.! (prev, k))) k) !! 0
