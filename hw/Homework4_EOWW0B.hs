module Homework4 where

strangeSum :: Integer -> Integer
strangeSUm 0 = 1
strangeSum x = (strangeSum(x - 1) ** 2) + 1


areaOfCircle :: Double -> Double
areaOfCircle 0 = 0.0
areaOfCircle 1 = pi
areaOfCircle r = r**2 * pi


sinApprox :: Double -> Integer -> Double

