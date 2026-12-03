{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

import Control.Monad (liftM2)
import Data.List (elemIndex, sortOn)
import Data.Maybe (catMaybes)
import Data.Function (applyWhen)

parse :: String  -> [Int]
parse = catMaybes . map (flip elemIndex "roygbv")

part1 :: [Int] -> Int
part1 = foldl (liftM2 (.) (+) (((flip applyWhen (+6) =<< (<= 0)) .) . subtract . flip mod 6)) 0

part2 :: [Int] -> Int
part2 = part1 . sortOn ((flip applyWhen (subtract 6) =<< (== 0)) . negate)

main :: IO ()
main = do
  input <- parse <$> readFile "day2.txt"
  print . part1 $ input
  print . part2 $ input
