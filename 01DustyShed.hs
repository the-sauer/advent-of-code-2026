import Data.List (intersperse, nub, sortBy)
import System.IO (IOMode (..), hGetContents, openFile)

example = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

parse :: String -> [Int]
parse = (map read) . lines

leastCommon :: [Int] -> [Int]
leastCommon l = nub $ (sortBy (\x y -> compare (count x l) (count y l))) l
  where
    count q (t:ts) = if q == t then 1 + count q ts
                               else     count q ts
    count _     [] = 0    

mostCommon :: [Int] -> [Int]
mostCommon = reverse . leastCommon

prod :: [Int] -> Int
prod = foldr (*) 1

part1 :: [Int] -> Int
part1 = prod . (take 3) . mostCommon

part2 = prod . (take 3) . leastCommon

main :: IO ()
main = do
  input <- openFile "input" ReadMode >>= hGetContents >>= return . parse
  putStrLn "Testing implementation for part one"
  putStrLn $ "  Expected 186276, got " ++ (show $ part1 example)
  putStrLn $ "  from IDs " ++ (show (take 3 (mostCommon example)))
  putStrLn "\nTesting implementation for part two"
  putStrLn $ "  Expected 193050, got " ++ (show $ part2 example)
  putStrLn $ "  from IDs " ++ (show (take 3 (mostCommon example)))
  putStrLn $ "\nPart One: " ++ (show $ part1 input)
  putStrLn $ "\nPart Two: " ++ (show $ part2 input)
  return ()
