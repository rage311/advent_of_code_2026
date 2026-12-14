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
  = Oct
  | Bksp
  | Mult Int
  | Div Int
  | Append Int
  | Replace Int Int
  deriving (Eq, Show)

parseOp :: String -> Maybe Button
parseOp "oct"     = Just Oct
parseOp "bksp"    = Just Bksp
parseOp ('*' : x) = Mult <$> TR.readMaybe x
parseOp ('/' : x) = Div <$> TR.readMaybe x
parseOp input = splitResult $ map T.unpack $ T.splitOn "->" $ T.pack input
  where
    splitResult [input] = Append <$> TR.readMaybe input
    splitResult (from:to:_) = Replace <$> TR.readMaybe from <*> TR.readMaybe to

parseButton :: String -> Maybe Button
parseButton input = parseOp $ takeWhile (/= ']') $ drop 1 input

decimalToOctal :: Int -> Int
decimalToOctal 0 = 0
decimalToOctal input = read $ go input
  where
    go 0 = ""
    go x = go (x `div` 8) ++ (show $ x `mod` 8)

applyButton :: Button -> Int -> Int
applyButton Oct start = decimalToOctal start
applyButton Bksp start =
  let startStr = show start
   in if length startStr > 1 then read $ init startStr else 0
applyButton (Mult x) start = start * x
applyButton (Div x) start = start `div` x
applyButton (Append x) start = read $ show start <> show x
applyButton (Replace x y) start =
  -- using T.pack for Text in order to use T.replace
  let xStr     = T.pack $ show x
      yStr     = T.pack $ show y
      startStr = T.pack $ show start
   in read $ T.unpack $ T.replace xStr yStr startStr

processButtons :: [Button] -> Int
processButtons buttons = foldl (\acc x -> applyButton x acc) 0 buttons

part1 :: [String] -> Int
part1 inputLines = sum $ nub $ sort $ map processButtons buttonCombos
  where
    buttons = map (fromJust . parseButton) $ words $ head inputLines
    buttonCombos = concatMap (\reps -> replicateM reps buttons) [0 .. 3]

part2 :: [String] -> Int
part2 inputLines = undefined

checkTest :: Int -> Int -> IO ()
checkTest result testAnswer = do
  print result
  putStrLn $
    "Asserting: our result ("
      ++ show result
      ++ ") == test answer ("
      ++ show testAnswer
      ++ ")"
  assert (result == testAnswer) $ return ()

main :: IO ()
main = do
  args <- getArgs
  assert (length args > 0) $ return ()
  let part = head args
  putStrLn $ "Running: " ++ part

  inputLines <- lines <$> readFile (fileName part)

  case part of
    "test1" -> checkTest (part1 inputLines) test1Answer
    "test2" -> checkTest (part2 inputLines) test2Answer
    "part1" -> print $ part1 inputLines
    "part2" -> print $ part2 inputLines
    _ -> putStrLn $ "invalid part: " ++ part
