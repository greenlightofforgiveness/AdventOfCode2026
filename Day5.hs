module Main (main) where
import Data.Char (isDigit, digitToInt)
import Numeric (showOct)
import qualified Data.Set as Set
import Data.List.Split (splitOn)

main :: IO ()
main = do
    contents <- splitOn " " <$> readFile "input.txt"
    putStrLn $ analyze contents
    
analyze s = (show $ sum $ Set.toList $ Set.fromList $ s1 ++ s2 ++ s3) ++ "\n" ++ 
            (show $ sum $ Set.toList $ iterate' (Set.fromList (ansStart 0)))
                where funcs = map buildFuncs s
                      ansStart start = map (\x -> (funcs !! x) start) [0 .. 8]
                      iterate' x = let ans = Set.fromList $ filter (< 10000) (concatMap ansStart (Set.toList x)) in if Set.isSubsetOf ans x then x else iterate' (Set.union ans x)
                      s1 = ansStart 0
                      s2 = concatMap ansStart s1
                      s3 = concatMap ansStart s2
                      
buildFuncs :: String -> (Int -> Int)
buildFuncs s | s == "[oct]" = (\x -> read (showOct x "")  :: Int)
             | s == "[bksp]" = (\x -> x `div` 10)
             | '/' `elem` s = (\x -> x `div` (digitToInt $ d !! 0))
             | '*' `elem` s = (\x -> x * (digitToInt $ d !! 0))
             | '>' `elem` s = (\x -> read (map (\c -> if (c == (d !! 0)) then (d !! 1) else c) (show x)) :: Int)             
             | otherwise = (\x -> x * 10 + (digitToInt $ d !! 0))
                             where d = filter isDigit s
