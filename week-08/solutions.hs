import Data.Char
import Data.List

main :: IO()
main = do
  print 8
  print ((\ a b -> a * b) 1 2)
  print ([] :: [Int])
  print [1,2,3]
  print (2:[3,4])
  print (head [1,2,3])
  print (tail [1,2,3])
  print (null [1,2])
  print ([1,2,3] == [])
  print (incrementAllBy [1,2,3] 5)


incrementAllBy :: [Int] -> Int -> [Int]
incrementAllBy xs x =
  if xs == [] then []
  else (head xs + x) : incrementAllBy (tail xs) x

incrementAllBy' :: [Int] -> Int -> [Int]
incrementAllBy' [] _ = []
incrementAllBy' xs x =
  (head xs + x) : incrementAllBy (tail xs) x

incrementAllBy'' :: [Int] -> Int -> [Int]
incrementAllBy'' [] _ = []
incrementAllBy'' (a:as) x =
  (a + x) : incrementAllBy as x

incrementAllBy''' :: [Int] -> Int -> [Int]
incrementAllBy''' as x = map (\ a -> a + x) as

incrementAllBy'''' :: [Int] -> Int -> [Int]
incrementAllBy'''' as x = [a + x | a <- as]

multiplyAllBy :: [Int] -> Int -> [Int]
multiplyAllBy xs x = map (* x) xs

filterSmallerThan :: [Int] -> Int -> [Int]
filterSmallerThan as x = [a | a <- as, a >= x]

filterSmallerThan' :: [Int] -> Int -> [Int]
filterSmallerThan' as x = filter (>= x) as

toList :: Integer -> [Integer]
toList n = helper [] n
  where
    helper res k =
      if k < 10 then k : res
      else helper ((k `mod` 10) : res) (k `div` 10)

-- String == [Char]

toList' :: Integer -> [Int]
toList' n = map (\ c -> ord c - ord '0') (show n)

toList'' :: Integer -> [Int]
toList'' n = map digitToInt (show n)

toList''' :: Integer -> [Int]
toList''' = (map digitToInt) . show

isAscending :: Integer -> Bool
isAscending n = helper (toList n)
  where
    helper [_] = True
    helper (d1:d2:ds) = d1 <= d2 && helper (d2:ds)

isAscending' :: Integer -> Bool
isAscending' n =
  all (\ (d1, d2) -> d1 <= d2) (zip digits (tail digits))
  where
    digits = toList n

digits :: String -> String
digits = filter (\ c -> c >= '0' && c <= '9')

digits' :: String -> String
digits' = filter isDigit

digitsSum :: String -> Int
digitsSum ds = 
  foldl (+) 0 [digitToInt d | d <- ds, isDigit d]

digitsSum' :: String -> Int
digitsSum' ds = sum [digitToInt d | d <- ds, isDigit d]

digitsSum'' :: String -> Int
digitsSum'' ds =
  sum (map digitToInt (filter isDigit ds))

digitsSum''' :: String -> Int
digitsSum''' = sum . (map digitToInt) . (filter isDigit)

capitalize :: String -> String
capitalize str =
  [if c >= 'a' && c <= 'z' then toUpper c else c | c <- str]
  where toUpper c = chr (ord c - ord 'a' + ord 'A')

isCapitalized :: String -> Bool
isCapitalized str = str == capitalize str

isCapitalized' :: String -> Bool
isCapitalized' = all (\ c -> c < 'a' || c > 'z')
