{-# LANGUAGE OverloadedStrings #-}

import Data.List (group, sort)
import Data.List.NonEmpty qualified as NE

part1 :: NE.NonEmpty String -> Int
part1 inputLines = foldl (\acc (_, x) -> acc * x) 1 (take 3 sorted)
  where
    parsedLines = NE.map (read @Int) inputLines
    sorted = NE.reverse $ NE.sort $ NE.map (\xs -> (length xs, NE.head xs)) $ NE.group $ NE.sort parsedLines

part2 :: [String] -> Int
part2 inputLines = foldl (\acc (_, x) -> acc * x) 1 (take 3 sorted)
  where
    parsedLines = map (read @Int) inputLines
    sorted = sort $ map (\xs -> (length xs, head xs)) $ group $ sort parsedLines

main :: IO ()
main = do
  inputLines <- lines <$> readFile "input.txt"
  let neLines = NE.fromList inputLines
  print neLines
  print $ part1 inputLines
  print $ part2 inputLines

  return ()

test :: String
test =
  "57\n\
  \57\n\
  \55\n\
  \57\n\
  \76\n\
  \78\n\
  \57\n\
  \45\n\
  \43\n\
  \78\n\
  \43\n\
  \76\n\
  \43\n\
  \78\n\
  \57\n\
  \45\n\
  \57\n\
  \76\n\
  \43\n\
  \43\n\
  \76\n"
