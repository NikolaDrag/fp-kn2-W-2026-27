main :: IO()
main = do
  print $ primesInRange 1 100

isPrime :: Int -> Bool
isPrime n = [1, n] == [d | d <- [1..n], n `mod` d == 0]

primesInRange :: Int -> Int -> [Int]
primesInRange a b = [n | n <- [a..b], isPrime n]

prodSumDiv :: [Integer] -> Integer -> Integer
prodSumDiv ns k =
  product [n | n <- ns, sumDivisors n `mod` k == 0]
  where
    sumDivisors n = sum [d | d <- [1..n], mod n d == 0]

isSorted :: [Int] -> Bool
isSorted xs = and [a <= b | (a, b) <- zip xs (tail xs)]

isSorted' :: [Int] -> Bool
isSorted' (a:b:xs) = a <= b && isSorted (b:xs)
isSorted' _ = True

insert :: Int -> [Int] -> [Int]
insert x [] = [x]
insert x ys@(a:as) =
  if x > a 
    then a : insert x as
    else x:ys

insert' :: Int -> [Int] -> [Int]
insert' x xs = lower ++ x:upper
  where
    lower = takeWhile (< x) xs
    upper = dropWhile (< x) xs

insert'' :: Int -> [Int] -> [Int]
insert'' x xs = lower ++ x:upper
  where
    (lower, upper) = span (< x) xs

merge :: [Int] -> [Int] -> [Int]
merge [] ys = ys
merge xs [] = xs
merge xs@(a:as) ys@(b:bs) =
  if a < b then a : merge as ys
  else b : merge (a:as) bs

insertionSort :: [Int] -> [Int]
insertionSort = foldr insert []

maximize :: (Ord a, Num a) => [(a -> a)] -> (a -> a)
maximize fs =
  \ x -> snd $ maximum [(abs fx, fx) | fx <- [f x | f <- fs]]

fn :: (Ord a, Num a) => (a -> a)
fn = maximize [(\x -> x*x*x),(\x -> x+1)]
