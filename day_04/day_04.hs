import Control.Exception (assert)
import Control.Monad (replicateM)
import Data.List
import Data.Maybe
import System.Environment (getArgs)

test1Answer :: Int
test1Answer = 16

test2Answer :: Int
test2Answer = undefined

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

validInstr :: String -> String -> Bool
validInstr target instr = (len >= length instr) && wildcardMatch target cycledInstr
  where
    len = length target
    cycledInstr = take len $ cycle instr

-- needle must be >= length of wildStr
wildcardMatch :: String -> String -> Bool
wildcardMatch wildStr needle =
  let realCharPos = [(x, ch) | (x, ch) <- zip [0 ..] wildStr, ch /= '?']
   in all (\(x, ch) -> needle !! x == ch) realCharPos

wildcardPermuts :: Int -> [Char] -> [[Char]]
wildcardPermuts maxLen reqChars =
  sortBy (\a b -> length a `compare` length b) replications
  where
    replications = concatMap (\x -> replicateM x reqChars) [1 .. maxLen]

findValidInstruction :: String -> String
findValidInstruction input =
  case length uniqLetters of
    0 -> "r"
    1 -> uniqLetters
    _ -> fromMaybe "" maybeValid
  where
    uniqLetters = nub $ filter (/= '?') input
    maybeValid =
      find (\instr -> validInstr input instr) $
        wildcardPermuts
          (length input)
          uniqLetters

part1 :: [String] -> Int
part1 inputLines = sum $ map (length . findValidInstruction) inputLines

part2 :: [String] -> Int
part2 inputLines = undefined

main :: IO ()
main = do
  args <- getArgs
  assert (length args > 0) $ return ()
  let part = head args
  putStrLn $ "Running: " ++ part

  inputLines <- lines <$> readFile (fileName part)
  print $ wildcardMatch "o??v???y" "ovyvoovy"

  case part of
    "test1" -> do
      let part1Result = part1 inputLines
      print part1Result
      putStrLn $
        "Asserting: our result ("
          ++ show part1Result
          ++ ") == test answer ("
          ++ show test1Answer
          ++ ")"
      assert (part1Result == test1Answer) $ return ()
    "test2" -> do
      let part2Result = part2 inputLines
      print part2Result
      putStrLn $
        "Asserting: our result ("
          ++ show part2Result
          ++ ") == test answer ("
          ++ show test2Answer
          ++ ")"
      assert (part2Result == test2Answer) $ return ()
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _ -> putStrLn $ "invalid part: " ++ part
