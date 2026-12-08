import Data.List (intersperse, nub, sortBy)
import System.IO (IOMode (..), hGetContents, openFile)

example = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

parse :: String -> [Int]
parse = (map read) . lines 

mostCommon :: [Int] -> [Int]
mostCommon l = reverse $ nub $ (sortBy (\x y -> compare (count x l) (count y l))) l 
  where
    count q (t:ts) = if q == t then 1 + count q ts
                               else     count q ts
    count _     [] = 0    

prod :: [Int] -> Int
prod = foldr (*) 1

part1 :: [Int] -> Int
part1 = prod . (take 3) . mostCommon

main :: IO ()
main = do
  fileHandle <- openFile "input" ReadMode
  content <- hGetContents fileHandle
  input <- return $ parse content
  putStrLn "Testing implementation for part on"
  putStrLn $ "  Expected 186276, got " ++ (show $ part1 example)
  putStrLn $ "  from IDs " ++ (show (take 3 (mostCommon example))) 
  putStrLn $ "\nPart 1: " ++ (show $ part1 input) 
  return ()

