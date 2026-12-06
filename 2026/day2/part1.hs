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

main :: IO ()
main = print $ dist instructions
