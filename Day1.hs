module Main (main) where
import Data.Functor ((<$>))
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Ord (compare)
import System.IO
   
main = do  
    contents <- lines <$> readFile "input.txt"
    putStrLn $ analyze contents

analyze :: [String] -> String
analyze s = (show z1) ++ "  " ++ (show z2)
                where x = List.map (\x -> read x :: Int) s
                      y1 = List.sortBy (\(_,a) (_,b) -> compare b a) $ Map.toList $ Map.fromListWith (+) (zip x (repeat 1))
                      y2 = List.sortBy (\(_,a) (_,b) -> compare a b) $ Map.toList $ Map.fromListWith (+) (zip x (repeat 1))
                      z1 = (fst $ y1 !! 0) * (fst $ y1 !! 1) * (fst $ y1 !! 2)
                      z2 = (fst $ y2 !! 0) * (fst $ y2 !! 1) * (fst $ y2 !! 2)
