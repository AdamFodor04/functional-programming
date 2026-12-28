module Homework6 where

rotateLeft :: [a] -> [a]
rotateLeft [] = []
rotateLeft (x:xs) = xs ++ [x]

alternatingSum :: [Integer] -> Integer
alternatingSum [] = 0
alternatingSum (x:xs) = x - alternatingSum xs

{-
alternatingSum :: [Integer] -> Integer
alternatingSum xs =
sum (zipWith (*) (cycle [1, -1]) xs)

másik megoldás, ez ai-al íródott, de utánanéztem a dolgoknak, mert nekem ez volt az első gondolatom
sum n=0 fut k-1-ig (-1)**n an, ez volt a fejemben
zipWith: ()-be kell megadni a műveletet majd utána a listát / listákat amin el akarjuk végezni a műveletet,  
cycle: listát x elemig ismétel pl.: 5 [1,2,3] -> [1,2,3,1,2] 
-}

countElem :: Eq a => a -> [a] -> Int
countElem _ [] = 0
countElem i (x:xs)
    | i == x = 1 + countElem i xs
    | otherwise = countElem i xs

positivePrefix :: [Integer] -> [Integer]
positivePrefix [] = []
positivePrefix (x:xs)
    | x > 0 = x : positivePrefix xs
    | otherwise = []

-- x : lista -> x az lista elejére kerül

myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x:xs) = myReverse xs ++ [x]

-- x ++ lista -> x a lista végére kerül

isPalindrome :: Eq a => [a] -> Bool
isPalindrome [] = True
isPalindrome [x] = True
isPalindrome xs = xs == myReverse xs

dotProduct :: [Integer] -> [Integer] -> Integer
dotProduct [] _ = 0
dotProduct _ [] = 0
dotProduct (x:xs) (y:ys) = x * y + dotProduct xs ys

splitSign :: [Integer] -> ([Integer], [Integer])
splitSign [] = ([],[])
splitSign (x:xs)
    | x >= 0 = (x : pozitiv, negativ)
    | otherwise = (pozitiv, x : negativ)
    where 
        (pozitiv, negativ) = splitSign xs