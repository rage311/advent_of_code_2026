import Control.Exception (assert)
import Data.List
import Data.Maybe
import System.Environment (getArgs)

test1Answer :: Int
test1Answer = 1

test2Answer :: Int
test2Answer = undefined

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

findSquares :: [[(Int, Int)]] -> [(Int, Int)] -> [(Int, Int)]
findSquares byRow trees = go trees
  where
    go [] = []
    go [_] = []
    go ((trX, trY) : trs) =
      filter
        ( \(trX', trY') ->
            let offset = trX' - trX
             in elem (trX, trY + offset) trees && elem (trX', trY + offset) trees
        )
        trees
        <> go trs

part1 :: [String] -> [[(Int, Int)]]
part1 inputLines = grid -- findSquares grid
  where
    byRow = groupBy (\a b -> snd a == snd b) $ grid inputLines

-- grid =
--   map
--     ( \(y, str) ->
--         map (\(x, ch) -> (x, y)) $ zip [0 ..] $ filter (== '#') str
--     )
--     $ zip [0 ..] inputLines

grid :: [String] -> [(Int, Int)]
grid inputLines =
  [ (x, y)
  | (y, str) <- zip [0 ..] inputLines,
    (x, ch) <- zip [0 ..] str,
    ch == '#'
  ]

-- [[(0, 0), (1, 0)]
-- ,[(0, 1), (1, 1)]

part2 :: [String] -> Int
part2 inputLines = undefined

main :: IO ()
main = do
  args <- getArgs
  assert (length args > 0) $ return ()
  let part = head args
  putStrLn $ "Running: " ++ part

  inputLines <- lines <$> readFile (fileName part)
  print $ gridFitty inputLines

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
    -- assert (part1Result == test1Answer) $ return ()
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
