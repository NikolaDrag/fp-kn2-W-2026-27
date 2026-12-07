import Data.Char
import Data.List
import Data.Function


main :: IO ()
main = do
  print 10

data Type1 = Cons1 Int | Cons1_2 Int Int
  deriving (Eq, Show)
v1 :: Type1
v1 = Cons1 10

data Type2 = Cons2 { param1 :: Int } deriving Show
v2_1 :: Type2
v2_1 = Cons2 10
v2_2 :: Type2
v2_2 = Cons2 { param1 = 10 }

type Param2 = Int
data Type3 = Cons3 Param2
v3 :: Type3
v3 = Cons3 10

data Shape = Circle Double
           | Rectangle Double Double
           | Triangle Double Double Double
--           deriving Show

s1 :: Shape
s1 = Triangle 3 4 5

instance Show Shape where
  show (Circle r) = "Circle: r = " ++ show r
  show (Rectangle a b) = "Rectangle: a = " ++ show a ++ ", b = " ++ show b
  show (Triangle a b c) =
    "Triangle: a = " ++ show a ++ ", b = " ++ show b ++ ", c = " ++ show c

perimeter :: Shape -> Double
perimeter s = case s of
  (Circle r)       -> pi * 2 * r
  (Rectangle a b)  -> 2 * (a + b)
  (Triangle a b c) -> a + b + c

area :: Shape -> Double
area (Circle r)       = pi * r * r
area (Rectangle a b)  = a * b
area (Triangle a b c) = sqrt (p * (p - a) * (p - b) * (p - c))
  where p = (a + b + c) / 2

sumArea :: [Shape] -> Double
sumArea = sum . (map area)

sumArea' :: [Shape] -> Double
sumArea' ss = sum [area s | s <- ss]

sumTriangleArea :: [Shape] -> Double
sumTriangleArea ss = sum [area s | s@(Triangle _ _ _) <- ss]

biggestShape :: [Shape] -> Shape
biggestShape =
  foldr1 (\ s1 s2 -> if area s1 > area s2 then s1 else s2)

biggestShape' :: [Shape] -> Shape
biggestShape' = maximumBy (compare `on` area)

data BTree = Empty | Node Int BTree BTree
  deriving (Eq, Show)

t1 :: BTree                               --    5
t1 = Node 5 (Node 2 Empty                 --   / \
                    (Node 3 Empty Empty)) --  2   6
            (Node 6 Empty Empty)          --   \
                                          --    3 

t2 :: BTree                               --    5
t2 = Node 5 (Node 3 Empty Empty)          --   / \
            (Node 4 (Node 5 Empty Empty)  --  3   4
                    (Node 7 Empty Empty)) --     / \
                                          --    5   7


t3 :: BTree                               
t3 = Node 1 (Node 2 (Node 4 (Node  8 Empty Empty)  
                            (Node  9 Empty Empty))  
                    (Node 5 (Node 10 Empty Empty)  
                            (Node 11 Empty Empty)))          
            (Node 3 (Node 6 (Node 12 Empty Empty)  
                            (Node 13 Empty Empty))  
                    (Node 7 (Node 14 Empty Empty)  
                            (Node 15 Empty Empty)))
                                          
size :: BTree -> Int
size Empty = 0
size (Node _ lt rt) = 1 + size lt + size rt

height :: BTree -> Int
height Empty = 0
height (Node _ lt rt) = 1 + max (height lt) (height rt)

sumTree :: BTree -> Int
sumTree Empty = 0
sumTree (Node v lt rt) = v + sumTree lt + sumTree rt

sumLeaves :: BTree -> Int
sumLeaves Empty = 0
sumLeaves (Node v Empty Empty) = v
sumLeaves (Node _ lt rt) = sumLeaves lt + sumLeaves rt

inorder :: BTree -> [Int]
inorder Empty = []
inorder (Node v lt rt) = inorder lt ++ [v] ++ inorder rt

getLevel :: Int -> BTree -> [Int]
getLevel _ Empty = []
getLevel 0 (Node v _ _) = [v]
getLevel k (Node _ lt rt) = getLevel (k - 1) lt ++ getLevel (k - 1) rt


allPaths :: BTree -> Int -> Int -> [[Int]]
allPaths Empty _ _ = []
allPaths t@(Node u lt rt) v k =
  if v == u then getPaths t k ++ allPaths lt v k ++ allPaths rt v k
  else allPaths lt v k ++ allPaths rt v k
  where
    getPaths Empty _ = []
    getPaths (Node v _ _) 0 = [[v]]
    getPaths (Node v lt rt) k =
      (if ltPaths /= [] then map (v:) ltPaths else [])
      ++ if rtPaths /= [] then map (v:) rtPaths else []
      where ltPaths = getPaths lt (k - 1)
            rtPaths = getPaths rt (k - 1)

allPaths' :: BTree -> Int -> Int -> [[Int]]
allPaths' Empty _ _ = []
allPaths' t@(Node u lt rt) v k =
  (if v == u then getPaths k t else []) ++ allPaths' lt v k ++ allPaths' rt v k
  where
    getPaths _ Empty = []
    getPaths 0 (Node v _ _) = [[v]]
    getPaths k (Node v lt rt) =
      map (v:) (concatMap (getPaths (k - 1)) [lt, rt])
