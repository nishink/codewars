-- https://www.codewars.com/kata/5464cbfb1e0c08e9b3000b3e
-- Happy numbers

module IsHappy where

isHappy :: Integer -> Bool
isHappy n = f n []
  where
    f 1 _ = True
    f x seen
      | x `elem` seen = False
      | otherwise     = f (sumOfSquares x) (x:seen)
    
    sumOfSquares 0 = 0
    sumOfSquares m = let (q, r) = m `divMod` 10 in r^2 + sumOfSquares q

{-
ハッピーナンバーとは、各桁の数字を二乗して足し合わせ、その結果を繰り返すことで最終的に1になる数のこと。
例えば、7はハッピーナンバーである。
7 → 49 → 97 → 130 → 10 → 1
一方で、3はハッピーナンバーではない。
3 → 9 → 81 → 65 → 61 → 37 → 58 → 89 → 145 → 42 → 20 → 4 → 16 → 37 → 58 → 89 → 145 → 42 → 20 → 4 ...

解き方としては、まず渡された数を各桁に分解し、それぞれの桁を二乗して足し合わせる。
その結果を再び各桁に分解し、同じ処理を繰り返す。
１になればハッピーナンバー、そうでなければハッピーナンバーではない。
１に到達する前に同じ数が出てきた場合は、ハッピーナンバーではない。
したがって、これまでの数をリストに保持しておき、同じ数が出てきた場合はハッピーナンバーではないと判断する。
-}