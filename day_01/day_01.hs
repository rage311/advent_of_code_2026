import Data.List (group, sort)

part1 :: [String] -> Int
part1 inputLines = foldl (\acc (_, x) -> acc * x) 1 (take 3 sorted)
  where
    parsedLines = map (read @Int) inputLines
    sorted = reverse $ sort $ map (\xs -> (length xs, head xs)) $ group $ sort parsedLines

part2 :: [String] -> Int
part2 inputLines = foldl (\acc (_, x) -> acc * x) 1 (take 3 sorted)
  where
    parsedLines = map (read @Int) inputLines
    sorted = sort $ map (\xs -> (length xs, head xs)) $ group $ sort parsedLines

main :: IO ()
main = do
  inputLines <- lines <$> readFile "input.txt"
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
