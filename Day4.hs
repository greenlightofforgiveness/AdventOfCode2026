module Main (main) where
import Data.List (nub, transpose, intercalate)

main :: IO ()
main = do
    contents <- lines <$> readFile "input.txt"
    print $ sum $ map minPeriodLen $ contents
    print $ minPeriodLen $ intercalate "" contents    
    
-- Solution by Gemini    

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf k xs = take k xs : chunksOf k (drop k xs)

validPeriod :: String -> Int -> Bool
validPeriod s len = all compatible cols
  where
    cols = transpose (chunksOf len s)
    compatible col = length (nub (filter (/= '?') col)) <= 1

minPeriodLen :: String -> Int
minPeriodLen s = head [ len | len <- [1 .. length s], validPeriod s len ]
