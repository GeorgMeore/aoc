module Main where

import Input

split :: (a -> Bool) -> [a] -> ([a], [a])
split p l =
  let iter t f [] = (t, f)
      iter t f (x:xs)
        | p x       = iter (x:t) f xs
        | otherwise = iter t (x:f) xs
   in iter [] [] l

sort :: Ord a => [a] -> [a]
sort [] = []
sort (x:xs) =
  let (l, r) = split (>= x) xs
   in sort l ++ [x] ++ sort r

count :: Eq a => [a] -> [(Int, a)]
count l =
  let update [] x = [(1, x)]
      update ((n, y):c) x
        | x == y    = (n+1, y):c
        | otherwise = (n, y):update c x
   in foldl update [] l

main :: IO ()
main = print $ product $ map snd $ take 3 $ sort $ count ids
