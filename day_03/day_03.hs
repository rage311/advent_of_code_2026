import Control.Exception (assert)
import Data.List
import Data.Maybe
import System.Environment (getArgs)

test1Answer :: Int
test1Answer = 30

test2Answer :: Int
test2Answer = 30

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

findSquares :: [[(Int, Int)]] -> [(Int, Int)] -> [((Int, Int), (Int, Int))]
findSquares [] _ = []
findSquares (row:rows) trees = go row <> findSquares rows trees
  where
    go [] = []
    go ((trX, trY):rest) =
      [ ((trX, trY), (trX', trY'))
        | (trX', trY') <- rest
        , let offset = trX' - trX
           in elem (trX, trY + offset) trees && elem (trX', trY + offset) trees
      ]
      <> go rest

part1 :: [String] -> Int
part1 inputLines = length $ findSquares (byRow inputLines) $ grid inputLines

byRow :: [String] -> [[(Int, Int)]]
byRow inputLines = groupBy (\a b -> snd a == snd b) $ grid inputLines

grid :: [String] -> [(Int, Int)]
grid inputLines =
  [ (x, y)
  | (y, str) <- zip [0 ..] inputLines,
    (x, ch) <- zip [0 ..] str,
    ch == '#'
  ]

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
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _ -> putStrLn $ "invalid part: " ++ part
