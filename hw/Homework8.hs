module Homework8 where

swapElems :: [a] -> [a]
swapElems [a,b] = [b,a]
swapElems [a,b,c] = [a,c,b]
swapElems _ = []

isIncreasing :: [Integer] -> Bool
isIncreasing [] = True
isIncreasing (x:[]) = True
isIncreasing (x:y:z:xs) = False
isIncreasing (x:y:xs)
    | x <= y = True
    | otherwise = False

prodOdds :: [Integer] -> Integer
prodOdds [] = 1
prodOdds (x:xs)
    | odd x = x * prodOdds xs
    | otherwise = prodOdds xs

numOfEq :: [Integer] -> [Integer] -> Int
numOfEq [] [] = 0
numOfEq (x:xs) (y:ys)
    | x == y = 1 + numOfEq xs ys
    | otherwise = numOfEq xs ys

multNeighbours :: [Integer] -> [Integer]
multNeighbours [] = []
multNeighbours (x:[]) = []
multNeighbours (x:y:xs)
    | x == 0 = y : multNeighbours (y:xs)
    | x /= 0 = x * y : multNeighbours (y:xs)
    | otherwise = multNeighbours (y:xs) 

numOfSameNeighbours :: [Integer] -> Integer
numOfSameNeighbours [] = 0
numOfSameNeighbours (x:[]) = 0
numOfSameNeighbours (x:y:xs)
    | x == y = 1 + numOfSameNeighbours (y:xs)
    | otherwise = numOfSameNeighbours (y:xs)

numberOfDivisors :: Integer -> [Integer]
numberOfDivisors n = [x | x <- [1..n],n `mod` x == 0]

getLength :: [Integer] -> Integer
getLength [] = 0
getLength (x:xs) = 1 + getLength xs

isPrime :: Integer -> Bool
isPrime x
    | getLength (numberOfDivisors x) == 2 = True
    | otherwise = False

primesToN :: Integer -> [Integer]
primesToN n = [x | x <- [1..n], isPrime x]

vowels :: String
vowels = "aeiouAEIOU"
vowelsLC :: String -> String
vowelsLC (x:xs)
    | x `elem` vowels = x : vowelsLC xs
    | otherwise = vowelsLC xs
vowelsLC [] = []

lengthLC :: [a] -> Int
lengthLC [] = 0
lengthLC (x:xs) = 1 + lengthLC xs

monotonousSeq :: Int -> [Int]
monotonousSeq n = [i | i <- [1..n], _ <- [1..i]]

time :: [(Int,Int)]
time = [(h, m) | h <- [0..23], m <- [0..59]]

mountain :: Integer -> [Integer]
mountain n = [1..n] ++ [n-1,n-2..2]

mountains :: Integer -> [Integer]
mountains n = concat [mountain x | x <- [1..n]]