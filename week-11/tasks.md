# Седмица 11 - задачи

Задача 1. Двоичното дърво, което използвахме досега винаги имаше Int във възлите си. Да се дефинира нов алгебричен тип BTree a, за който може да се определя и типа на възлите. За него да се:

a) преработи функцията sumTree от миналия път, като сега тя трябва да работи само за дървета, чиито възли настина могат да бъдат сумирани;

b) дефинира равенство на дървета.

Задача 2. Да се дефинира функцията getLevelsTree :: BTree a -> BTree (a,Int), която заменя всеки възел с двойка от стойността на възела и номера на нивото му 

Примерно дърво:

```haskell
t1 :: BTree Int                           --       1                   (1,0)
t1 = Node 1 (Node 2 (Node 5 Empty Empty)  --      / \                 /     \
                    Empty)                --     2   3     =>      (2,1)   (3,1)
            (Node 3 (Node 7 Empty Empty)  --    /   / \             /       / \
                    (Node 6 Empty Empty)) --   5   7   6        (5,2)   (7,2) (6,2)
```

Задача 3. Да се дефинира функция mapTree :: (a -> b) -> BTree a -> BTree b, която прилага дадена функция f към всеки възел на дървото.

Задача 4. Нека имаме типът за цвят data Color = Red | Green | Blue deriving (Read, Show, Eq). Дефинирайте функция maxDepthBlueNode :: BTree Color -> Int, която намира дълбочината на най-дълбокия (най-отдалечения от корена) връх с цвят Blue на дадено двоично дърво от тип Color.

Примерно дърво:

colorTree :: BTree Color                                            --            Blue
colorTree = Node Blue (Node Red (Node Green Empty Empty) Empty)     --           /    \
                      (Node Red (Node Blue (Node Green Empty Empty) --        Red      Red
                                           (Node Red Empty Empty))  --        /        /  
                                Empty)                              --     Green     Blue  
                                                                    --               /   \
                                                                    --            Green  Red
 

Задача 5. Дефинирайте функция maxDepthNode :: BTree Color -> Color -> Int, която намира дълбочината на най-дълбокия връх с цвят, подаден като аргумент, на дадено двоично дърво от тип Color. 


Задача 6. Да се дефинира алгебричен тип NTree а, който да представлява дърво с произволен брой наследника на всеки възел. За него да се дефинира функция size, която брои елементите му
Примерно дърво:

nTree1 :: NTree Int                               --       1
nTree1 = NNode 1 [(NNode 2 [(NNode 3 [NEmpty]),   --      / \
                            (NNode 4 [NEmpty]),   --     2   6
                            (NNode 5 [NEmpty])]), --    /|\  |
                  (NNode 6 [(NNode 7 [NEmpty])])] --   3 4 5 7

Задача 7. Казваме, че едно дърво е грациозно, ако абсолютните стойности на разликите между стойностите на всеки елемент и бащиния му са четни. Да се дефинира функция isGracious :: NTree Int -> Bool, която приема n-арно дърво и проверява дали то е грациозно

За допълнителни задачи за домашно от тази седмица - github на асистент Богомил Стоянов [homework.md](https://github.com/Bogomil-Stoyanov/FMI_CS_FP_2026-2027/blob/master/week12-polymorphic-types-classes/homework.md)
