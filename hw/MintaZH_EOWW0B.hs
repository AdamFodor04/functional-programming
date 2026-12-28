module MintaZH where
import Data.Char (toUpper, isLower)

doubleTriple :: [a] -> [a]
doubleTriple [] = []
doubleTriple (x:[]) = [x,x,x]
doubleTriple (x:y:[]) = [x,x,y,y]
doubleTriple (x:xs) = (x:xs)

lengthOfShorter :: [a] -> [b] -> Integer
lengthOfShorter _ [] = 0
lengthOfShorter [] _ = 0
lengthOfShorter (x:xs) (y:ys) = 1 + lengthOfShorter xs ys

compressLetters :: String -> String
compressLetters [] = []
compressLetters (x:[]) = [x]
compressLetters (x:y:xs)
    | x == y && isLower x = toUpper x : compressLetters xs
    | otherwise = x : compressLetters (y:xs)