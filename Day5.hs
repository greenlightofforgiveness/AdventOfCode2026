module Main (main) where
import Data.List (nub)
import Numeric
import qualified Data.Set as Set

main :: IO ()
main = do
    contents <- lines <$> readFile "input.txt"
    putStrLn $ analyze
    
analyze = (show $ sum $ Set.toList $ Set.fromList $ s1 ++ s2 ++ s3) ++ "\n" ++
          (show $ sum $ Set.toList $ iterate' (Set.fromList (ansStart 0)))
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
                      ansStart start = map (\x -> (funcs !! x) start) [0 .. 8]
                      iterate' x = let ans = Set.fromList $ filter (< 10000) (concatMap ansStart (Set.toList x)) in if Set.isSubsetOf ans x then x else iterate' ans
                      s1 = ansStart 0
                      s2 = concatMap ansStart s1
                      s3 = concatMap ansStart s2
