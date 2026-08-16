-- https://www.codewars.com/kata/56b7771481290cc283000f28
-- Find last Fibonacci digit [hardcore version]

module Codewars.Kata.LastFib where

lastFibDigit :: Integer -> Int
lastFibDigit n = (fibs !! fromIntegral (n `mod` 60)) `mod` 10
  where
    fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

{-
フィボナッチ数列の末尾の桁は60回周期でループする。
これを利用してnを60で割った余りを求め、
その余りに対応するフィボナッチ数の末尾の桁を返すことで、効率的に計算できる。
-}