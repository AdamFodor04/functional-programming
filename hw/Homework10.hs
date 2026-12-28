module Homework10 where

import Data.List (delete)
import Data.Char (isDigit, digitToInt)

type Bigram a = (a, a)

toBigrams :: [a] -> [Bigram a]
toBigrams (x:y:xs) = (x, y) : toBigrams (y:xs)
toBigrams _ = []

sharedElements :: Eq a => [a] -> [a] -> [a]
sharedElements [] _ = []
sharedElements (x:xs) ys
    | x `elem` ys = x : sharedElements xs (delete x ys)
    | otherwise = sharedElements xs ys

diceSorensenCoefficient :: Eq a => [a] -> [a] -> Maybe Double
diceSorensenCoefficient xs ys
    | denominator == 0 = Nothing
    | otherwise = Just (2 * fromIntegral common / fromIntegral denominator)
    where 
        a = toBigrams xs
        b = toBigrams ys
        common = length (sharedElements a b)
        denominator = length a + length b

readNat :: String -> Maybe Int
readNat [] = Nothing
readNat xs
    | all isDigit xs = Just (seged xs 0)
    | otherwise = Nothing
    where 
        seged [] akk = akk
        seged (x:xs) akk = seged xs (akk * 10 + digitToInt x)