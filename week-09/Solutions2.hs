--Зад1. primesInRange :: Integer -> Integer -> [Integer], която конструира списък от простите числа в интервала [a,b]


isPrime:: Integer ->Integer -> Bool
isPrime x y = if 1 < x && x < y then 
                                    if (mod y x) == 0 then False
                                    else isPrime (x + 1) y
                                else if y < 2 then False else True


primesInRange :: Integer -> Integer -> [Integer]
primesInRange a b = if a > b then []
                    else if isPrime 2 a then a : primesInRange (a + 1) b
                    else primesInRange (a + 1) b

--Зад2. Да се дефинира функция prodSumDiv :: [Integer] -> Integer -> Integer, която намира произведението на естествените числа в даден списък, сумата от делителите на които е кратна на k.

sumDivisors :: Integer -> Integer
sumDivisors x = if x <= 0 then 0 else helper x 0
    where
        helper n sum
            | n == 0 = sum
            | x `mod` n == 0 = helper (n-1) (sum + n)
            | otherwise = helper (n-1) sum

prodSumDiv :: [Integer] -> Integer -> Integer
prodSumDiv xs k = foldl (*) 1 (filter (\x -> x > 0 && sumDivisors x `mod` k == 0) xs)

--Задача 3. Да се дефинира функция isSorted :: [Int] -> Bool, която проверява дали списък е сортиран във възходящ ред.

isSorted :: [Int] -> Bool
isSorted [] = True
isSorted [x] = True
isSorted (x:y:xs) = if x <= y then isSorted(y:xs) else False

--Задача 4. Да се дефинира функция insert :: Int -> [Int] -> [Int], която добавя елемент в сортиран списък, като резултатният списък също е сортиран.
insert :: Int -> [Int] -> [Int]
insert x [] = [x]
insert x (y:xs) = if x <= y then x:y:xs else y : insert x xs

--Задача 5. Да се дефинира функция merge :: [Int] -> [Int] -> [Int], която получава два сортирани списъка и ги обединява така, че резултатът също да е сортиран.

merge :: [Int] -> [Int] -> [Int]
merge [] ys = ys
merge xs [] = xs
merge (x:xs) (y:ys) = if x <= y then x : merge xs (y:ys) else y : merge (x:xs) ys

--Задача 6. Да се реализира функция insertionSort :: [Int] -> [Int], която реализира сортиране чрез вмъкване върху списък.
insertionSort :: [Int] -> [Int]
insertionSort []     = []
insertionSort (x:xs) = insert x (insertionSort xs)
