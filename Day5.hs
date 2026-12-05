module Main (main) where
import Data.List (nub)
import Numeric
import qualified Data.Set as Set

main :: IO ()
main = do
    contents <- lines <$> readFile "input.txt"
    putStrLn $ analyze
    
analyze = show $ sum $ Set.toList $ Set.fromList $ map ans instrCand1 ++ map ans instrCand2 ++ map ans instrCand3
                where func1 x = read (map (\c -> if (c == '0') then '9' else c) (show x)) :: Int
                      func2 x = x `div` 10
                      func3 x = read (map (\c -> if (c == '1') then '9' else c) (show x)) :: Int
                      func4 x = x `div` 2
                      func5 x = read (showOct x "")  :: Int
                      func6 x = x * 10 + 3
                      func7 x = x * 10 + 2
                      func8 x = x * 9
                      func9 x = x * 5
                      funcs = [func1, func2, func3, func4, func5, func6, func7, func8, func9]
                      ans instr = foldl (\x y -> (funcs !! y) x) 0 instr
                      instrCand1 = [[a] | a <- [0 .. 8]]
                      instrCand2 = [[a, b] | a <- [0 .. 8], b <- [0 .. 8]]
                      instrCand3 = [[a, b, c] | a <- [0 .. 8], b <- [0 .. 8], c <- [0 .. 8]]
