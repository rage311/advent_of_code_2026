import Control.Exception (assert)
import System.Environment (getArgs)

test1Answer :: Int
test1Answer = undefined

test2Answer :: Int
test2Answer = undefined

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

part1 :: [String] -> Int
part1 inputLines = undefined

part2 :: [String] -> Int
part2 inputLines = undefined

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
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _       -> putStrLn $ "invalid part: " ++ part
