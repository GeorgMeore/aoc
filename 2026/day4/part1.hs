module Main where

import Input

slice :: Int -> [a] -> [[a]]
slice n [] = []
slice n l =
  let (x, y) = splitAt n l
   in x:slice n y

match :: String -> String -> (Bool, String)
match p s =
  let go _ "" acc = (True, reverse acc)
      go "" _ acc = (False, "")
      go (p:ps) (s:ss) acc
        | s == '?' = go ps ss (p:acc)
        | p == '?' = go ps ss (s:acc)
        | p == s   = go ps ss (s:acc)
        | otherwise = (False, "")
   in go p s ""

minRecurrentPrefix :: String -> Int
minRecurrentPrefix s =
  let check [p] = True
      check (x:y:rest) =
        let (ok, bindings) = match x y
         in ok && check (bindings:rest)
      (l:_) = [l | l <- [1..], check (slice l s)]
   in l

main :: IO ()
main = print $ sum (map minRecurrentPrefix barcodes)
