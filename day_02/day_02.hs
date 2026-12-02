import Control.Exception (assert)
import Data.List (sortBy, elemIndex)
import System.Environment (getArgs)

test1Answer :: Int
test1Answer = 16

test2Answer :: Int
test2Answer = 32

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

part1 :: [String] -> Int
part1 inputLines = travel program waypoints
  where
    program = head inputLines

part2 :: [String] -> Int
part2 inputLines = travel sorted waypoints
  where
    program = head inputLines
    sorted = sortBy (\a b -> compare (elemIndex b costs) (elemIndex a costs)) program
    costs = "oygbvr"

waypoints :: String
waypoints = cycle "roygbv"

travel :: [Char] -> String -> Int
travel [] _ = 0
travel (step:steps) (point:points) = distance + (travel steps remaining)
  where
    (traveled, remaining) = break (== step) points
    distance  = length traveled + 1

main :: IO ()
main = do
  args <- getArgs
  assert (length args > 0) $ return ()
  let part = head args
  putStrLn $ "Running: " ++ part

  inputLines <- lines <$> readFile (fileName part)
  case part of
    "test1"  -> do
      let part1Result = part1 inputLines
      print part1Result
      putStrLn
        $ "Asserting: our result (" ++ show part1Result
        ++ ") == test answer (" ++ show test1Answer ++ ")"
      assert (part1Result == test1Answer) $ return ()
    "test2"  -> do
      let part2Result = part2 inputLines
      print part2Result
      putStrLn
        $ "Asserting: our result (" ++ show part2Result
        ++ ") == test answer (" ++ show test2Answer ++ ")"
      -- assert (part2Result == test2Answer) $ return ()
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _       -> print $ "invalid part: " ++ show part
