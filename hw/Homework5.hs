module Homework5 where

import Data.Char (isUpper)

addByPairs :: [Integer] -> [Integer]
addByPairs [] = []
addByPairs [x] = [x]
addByPairs (x:y:xs) = x + y : addByPairs xs

removeCapitals :: String -> String
removeCapitals [] = []
removeCapitals (x:xs)
  | isUpper x = removeCapitals xs
  | otherwise = x : removeCapitals xs

doubleList :: [Integer] -> [Integer]
doubleList [] = []
doubleList (x:xs) = 2 * x : doubleList xs

myMaximum :: [Integer] -> Integer
myMaximum [x] = x
myMaximum (x:xs) = max x (myMaximum xs)

elimElem :: Eq a => a -> [a] -> [a]
elimElem _ [] = []
elimElem element (x:xs)
  | element == x = elimElem element xs
  | otherwise = x : elimElem element xs

myNub :: Eq a => [a] -> [a]
myNub [] = []
myNub (x:xs) = x : myNub (elimElem x xs)

injectElem :: a -> [a] -> [a]
injectElem _ [] = []
injectElem _ [x] = [x]
injectElem element (x:xs) = x : element : injectElem element xs

distance :: (Double, Double) -> (Double, Double) -> Double
distance (x1, y1) (x2, y2) =
  sqrt ((x2 - x1) ^ 2 + (y2 - y1) ^ 2)
