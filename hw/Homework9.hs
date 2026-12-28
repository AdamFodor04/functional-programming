module Homework9 where

data Day = Mon | Tue | Wed | Thu | Fri | Sat | Sun
  deriving (Show, Eq, Ord, Enum)

isWeekend :: Day -> Bool
isWeekend day = day >= Sat

tomorrow :: Day -> Day
tomorrow Sun = Mon
tomorrow day = succ day

yesterday :: Day -> Day
yesterday Mon = Sun
yesterday day = pred day

weekdays :: [Day]
weekdays = [Mon .. Fri]

keepWorkdays :: [Day] -> [Day]
keepWorkdays days = [day | day <- days, not (isWeekend day)]

data USTime = AM Int Int | PM Int Int
  deriving Eq

twoDigits :: Int -> String
twoDigits n
  | n < 10    = "0" ++ show n
  | otherwise = show n

instance Show USTime where
  show (AM h m) = twoDigits h ++ "." ++ twoDigits m ++ " am"
  show (PM h m) = twoDigits h ++ "." ++ twoDigits m ++ " pm"

minutesSinceMidnight :: USTime -> Int
minutesSinceMidnight (AM h m) = (h `mod` 12) * 60 + m
minutesSinceMidnight (PM h m) = (h `mod` 12) * 60 + m + 720

instance Ord USTime where
  t1 <= t2 = minutesSinceMidnight t1 <= minutesSinceMidnight t2