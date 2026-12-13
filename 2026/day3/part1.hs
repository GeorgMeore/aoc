module Main where

import Input

-- count pairs of numbers with a given difference in a sorted array
countDistPairs :: Int -> [Int] -> Int
countDistPairs d [] = 0
countDistPairs d (x:xs) =
  let iter l [] acc = acc
      iter [] (r:rs) acc = iter [r] rs acc
      iter (l:ls) (r:rs) acc
        | r - l < d = iter (l:(ls ++ [r])) rs acc
        | r - l > d  = iter ls (r:rs) acc
        | otherwise  = iter ls (r:rs) (acc + 1)
   in iter [x] xs 0

countTrees :: [String] -> Int
countTrees [] = 0
countTrees (x:xs) =
  let nsqr = sum [countDistPairs n [i | (i, a, b) <- (zip3 [1..] x y),
                                         a == '#' && b == '#']
                  | (n, y) <- (zip [1..] xs)]
   in nsqr + countTrees xs

main :: IO ()
main = print $ countTrees forest
