-- Задача 1. Да се дефинира тип Shape с 3 конструктора:

--Circle, който има 1 аргумент - радиус

--Rectangle, който има 2 аргумента - ширина и височина

--Triangle, който има 3 аргумента - 3 страни

--Нека Shape да е екземпляр на класа Show и за него да се дефинира метода show. 

data Shape = Circle Double | Rectangle Double Double | Triangle Double Double Double

instance Show Shape where
  show (Circle r) = "Radius " ++ show r
  show (Rectangle l w) = "Length: " ++ show l ++ " Width: " ++ show w
  show (Triangle a b c) = "Side a: " ++ show a ++ " Side b: " ++ show b ++ " Side c: " ++ show c  

  --Задача 2. За Shape да се дефинират:

--a) функция perimeter :: Shape -> Double, която намира периметъра на фигурата

--b) функция area :: Shape -> Double, която намира площта на фигурата

perimeter :: Shape -> Double
perimeter (Circle r) = 2 * pi * r 
perimeter (Rectangle a b) = 2*(a + b) 
perimeter (Triangle a b c) = a + b + c

area :: Shape -> Double
area (Circle r)       = pi * r * r
area (Rectangle a b)  = a * b
area (Triangle a b c) = sqrt (p * (p - a) * (p - b) * (p - c))
  where p = (a + b + c) / 2

--Задача 3. Да се дефинира функция sumArea, която приема списък от фигури и връща сумата от лицата на фигурите в списъка.

--Да се дефинира още една функция biggestShape, която намира фигурата с най-голяма площ.

sumArea :: [Shape] -> Double --или sumArea xs = sum (map area xs)
sumArea [] = 0
sumArea (x:xs) = area x + sumArea xs

biggestShape :: [Shape] -> Shape
biggestShape xs = foldr1 bigger xs
  where
    bigger s1 s2 = if area s1 > area s2
      then s1
      else s2

--Задача 4. Да се дефинират рекурсивен алгебричен тип двоично дърво (BTree) и следните функции:
--a) функция size, която намира броя на елементите на двоично дърво
--b) функция height, която намира височината на двоично дърво
--c) функция sumTree, която намира сумата от елементите на двоично дърво
--d) функция sumLeaves, която намира сумата елементите по листата на двоично дърво
--e) функция inorder, която обхожда двоично дърво в ред Ляво-Корен-Дясно и връща списък от стойностите на възлите на дървото при това обхождане.

data BTree = Empty | Node Int BTree BTree

size :: BTree -> Int
size Empty = 0
size (Node a left right) = 1 + size left + size right

height :: BTree -> Int
height Empty = 0
height (Node a left right) = 1 + max (height left) (height right)

sumTree :: BTree -> Int
sumTree Empty = 0
sumTree (Node a left right) = a + sumTree left + sumTree right

sumLeaves :: BTree -> Int
sumLeaves Empty = 0
sumLeaves (Node a Empty Empty) = a
sumLeaves (Node a left right) = sumLeaves left + sumLeaves right

inorder :: BTree -> [Int]
inorder Empty = []
inorder (Node a left right) = inorder left ++ [a] ++ inorder right

--Задача 5. Да се дефинира функция getLevel :: Int -> BTree -> [Int], която намира елементите на k-то ниво на двоично дърво.
getLevel :: Int -> BTree -> [Int]
getLevel _ Empty = [] -- !!
getLevel 0 (Node a left right) = [a]
getLevel k (Node a left right) = getLevel (k - 1) left ++ getLevel (k-1) right 

--Задача 6. Да се дефинира функция average :: BTree -> Double, която пресмята средно-аритметичното от записаното във върховете на двоично дърво.
average :: BTree -> Double
average Empty = 0
average t@(Node a left right) = fromIntegral (sumTree t) / (fromIntegral size t)

--Задача 7. Да се дефинира функция mirrorTree :: BTree -> BTree, която преобразува дърво в "огледалното" му.
mirrorTree :: BTree -> BTree
mirrorTree Empty = Empty
mirrorTree (Node a left right) = Node a (mirrorTree right) (mirrorTree left)

--Задача 8. Дефинирайте функция allPaths :: BTree -> Int -> Int -> [[Int]], която получава двоично дърво bt, стойност на възел v и цяло число k. 
--Функцията трябва да върне списък от всички пътища в дървото bt с дължина k и които започват от възел със стойност v.
allPaths :: BTree -> Int -> Int -> [[Int]]
allPaths Empty _ _ = []
allPaths (Node val left right) v k = if val /= v
  then allPaths left v k ++ allPaths right v k
  else paths (Node val left right) k ++ allPaths left v k ++ allPaths right v k

paths :: BTree -> Int -> [[Int]]
paths Empty _ = []
paths (Node val _ _) 0 = [[val]]
paths (Node val left right) k = map (val:) (paths left (k - 1)) ++ map (val:) (paths right (k - 1))

--inorder (mirrorTree t1)             -- → [6,5,3,2], обърнатото на inorder t1
--mirrorTree (mirrorTree t1) == t1    -- → True, иска deriving Eq
--Circle 2                                                 -- → Radius 2.0
--perimeter (Rectangle 3 4)                                -- → 14.0
--area (Triangle 3 4 5)                                    -- → 6.0
--sumArea [Rectangle 3 4, Triangle 3 4 5]                  -- → 18.0
--biggestShape [Circle 1, Triangle 3 4 5, Rectangle 1 2]   -- → Side a: 3.0 Side b: 4.0 Side c: 5.0

t1 :: BTree
t1 = Node 5 (Node 2 Empty (Node 3 Empty Empty)) (Node 6 Empty Empty)