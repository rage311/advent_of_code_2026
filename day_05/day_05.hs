{-# LANGUAGE OverloadedStrings #-}

import Control.Applicative
import Control.Exception (assert)
import Control.Monad (replicateM)
import Data.Char
import Data.List
import Data.Maybe
import Data.Text qualified as T
import System.Environment (getArgs)
import Text.Read qualified as TR

test1Answer :: Int
test1Answer = 4268

test2Answer :: Int
test2Answer = undefined

fileName :: String -> String
fileName "test1" = "test1.txt"
fileName "test2" = "test2.txt"
fileName _ = "input.txt"

data Button
  = Append Int
  | Mult Int
  | Div Int
  | Replace Int Int
  | Oct
  | Bksp
  deriving (Eq, Show)

parseLiteral :: String -> Maybe Button
parseLiteral "oct" = Just Oct
parseLiteral "bksp" = Just Bksp
parseLiteral input = Append <$> TR.readMaybe input

parseOp :: String -> Maybe Button
parseOp ('*' : x) = Mult <$> TR.readMaybe x
parseOp ('/' : x) = Div <$> TR.readMaybe x
parseOp input
  | "->" `isInfixOf` input =
      let inputTxt = T.pack input
          (x : y : _) = map T.unpack $ T.splitOn "->" inputTxt
       in Replace <$> TR.readMaybe x <*> TR.readMaybe y
  | otherwise = Nothing

parseButton :: String -> Maybe Button
parseButton input = parseLiteral content <|> parseOp content
  where
    content = takeWhile (/= ']') $ drop 1 input

decimalToOctal :: Int -> Int
decimalToOctal 0 = 0
decimalToOctal input = read $ go input
  where
    go 0 = ""
    go x = go (x `div` 8) ++ (show $ x `mod` 8)

applyButton :: Button -> Int -> Int
applyButton (Append x) start = read $ show start <> show x
applyButton (Mult x) start = start * x
applyButton (Div x) start = start `div` x
applyButton (Replace x y) start =
  -- using T.pack for Text in order to use T.replace
  let xStr = T.pack $ show x
      yStr = T.pack $ show y
      startStr = T.pack $ show start
   in read $ T.unpack $ T.replace xStr yStr startStr
applyButton Oct start = decimalToOctal start
applyButton Bksp start =
  let startStr = show start
   in if length startStr > 1
        then
          read $ init startStr
        else
          0

processButtons :: [Button] -> Int
processButtons buttons = foldl (\acc x -> applyButton x acc) 0 buttons

part1 :: [String] -> Int
part1 inputLines = sum $ nub $ sort $ map processButtons buttonCombos
  where
    buttons = fromJust $ sequence $ map parseButton $ words $ head inputLines
    buttonCombos = concatMap (\reps -> replicateM reps buttons) [0 .. 3]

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
      assert (part2Result == test2Answer) $ return ()
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _ -> putStrLn $ "invalid part: " ++ part
