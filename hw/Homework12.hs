module Homework12 where

longestWord :: String -> String
longestWord text = foldl (\best word ->
    if length word >= length best
    then word
    else best
    ) "" (words text)