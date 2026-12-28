module Homework11 where

import Data.List (group)

compress :: Eq a => [a] -> [(a, Int)]
compress xs = map (\g -> (head g, length g)) (group xs)

decompress :: Eq a => [(a, Int)] -> [a]
decompress xs = concatMap (\(x,n) -> replicate n x) xs
