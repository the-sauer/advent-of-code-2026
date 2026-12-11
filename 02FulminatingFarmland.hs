import System.IO (IOMode (..), hGetContents, openFile)

data WayPoint = Red | Orange | Yellow | Green | Blue | Violet

examples :: [(Int, String)]
examples = [(16, "obbvb"), (30, "vbgyor"), (35, "vvvvvv")]

parse :: String -> [WayPoint]
parse = map parseWaypoint
  where
    parseWaypoint 'r' = Red
    parseWaypoint 'o' = Orange
    parseWaypoint 'y' = Yellow
    parseWaypoint 'g' = Green
    parseWaypoint 'b' = Blue
    parseWaypoint 'v' = Violet

wayPointDist w1 w2 | (numValue w2) > (numValue w1)  = (numValue w2) - (numValue w1)
                   | otherwise                      = (numValue w2) - (numValue w1) + 6
  where
    numValue Red = 0
    numValue Orange = 1
    numValue Yellow = 2
    numValue Green = 3
    numValue Blue = 4
    numValue Violet = 5

part1 = sum . map (uncurry wayPointDist) . waypointPairs

waypointPairs ws = zip (Red:ws) ws 

main :: IO ()
main = do
  input <- openFile "input" ReadMode >>= hGetContents >>= return . parse
  putStrLn "Testing implementation for part one"
  putStrLn $ foldr (++) "" $ map (\(e, s) ->  "  Expected " ++ show e ++ ", got " ++ (show $ part1 $ parse s) ++ "\n") examples
--   putStrLn "\nTesting implementation for part two"
--   putStrLn $ "  Expected 193050, got " ++ (show $ part2 example)
  putStrLn $ "\nPart One: " ++ (show $ part1 input)
--   putStrLn $ "\nPart Two: " ++ (show $ part2 input)
  return ()
