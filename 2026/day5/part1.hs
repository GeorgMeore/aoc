module Main where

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

uniq :: Ord a => [a] -> [a]
uniq l =
  let dedup []  = []
      dedup [x] = [x]
      dedup (x:y:t)
        | x == y = dedup (y:t)
        | otherwise = x:(dedup (y:t))
   in dedup (sort l)

app :: Int -> Int -> Int
app x = (+ x) . (* 10)

oct :: Int -> Int
oct x
  | x < 8 = x
  | otherwise = x `mod` 8 + 10 * oct (x `div` 8)

rep :: Int -> Int -> Int -> Int
rep from to x =
  let d = x `mod` 10
      d' = if d == from
             then to
             else d
   in if x >= 10
        then d' + 10 * rep from to (x `div` 10)
        else d'

bksp :: Int -> Int
bksp x = x `div` 10

tuples :: Int -> [a] -> [[a]]
tuples 0 _ = [[]]
tuples n l = [h:t | t <- tuples (n - 1) l, h <- l]

buttons :: [Int -> Int]
buttons =
  [app 9,
   (* 9),
   (`div` 2),
   (rep 1 9),
   oct,
   bksp]

main :: IO ()
main = print $ sum $ uniq [(b3 . b2 . b1) 0| [b1, b2, b3] <- tuples 3 buttons]
