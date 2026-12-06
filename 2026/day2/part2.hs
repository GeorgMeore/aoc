module Main where

import Input

next :: Char -> Char
next 'r' = 'o'
next 'o' = 'y'
next 'y' = 'g'
next 'g' = 'b'
next 'b' = 'v'
next 'v' = 'r'

dist :: String -> Int
dist i =
  let iter p s "" = s
      iter p s (i:is)
        | next p == i = iter (next p) (s+1) is
        | otherwise   = iter (next p) (s+1) (i:is)
   in iter 'r' 0 i

count :: Eq a => [a] -> [(Int, a)]
count l =
  let update [] x = [(1, x)]
      update ((n, y):c) x
        | x == y    = (n+1, y):c
        | otherwise = (n, y):update c x
   in foldl update [] l

perm :: [a] -> [[a]]
perm [] = [[]]
perm (x:xs) =
  let p = perm xs
      ins x [] = [[x]]
      ins x l@(y:ys) = (x:l):(map (y:) (ins x ys))
   in concatMap (ins x) p

-- NOTE: if you maximize the distance, it only makes sense
-- to do same-color instructions one after another
main :: IO ()
main =
  let steps   = count instructions
      maxcost = maximum (map dist (perm (map snd steps)))
   in print $ maxcost + sum [(c - 1)*6 | (c, _) <- steps]
