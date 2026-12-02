{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

import Control.Monad (liftM2)
import Data.List (find, sortOn)

toMap :: Eq a => [a] -> [(a, Int)]
toMap = foldr ((liftM2 . liftM2) (:) (liftM2 (.) (,) (((maybe 1 (succ . snd)) .) . find . (. fst) . (==))) (filter . (. fst) . (/=))) []

parse :: String  -> [(Int, Int)]
parse = toMap . map read . lines

solve :: (Int -> Int) -> [(Int, Int)] -> Int
solve = ((product . take 3 . map fst) .) . sortOn . (. snd)

main :: IO ()
main = do
  input <- parse <$> readFile "day1.txt"
  print . solve negate $ input
  print . solve id $ input
