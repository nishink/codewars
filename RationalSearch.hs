-- https://www.codewars.com/kata/6378d155233c3f004a3bcef0
-- Rational search

module RationalSearch where

import Data.Ratio

findR :: Rational -> Rational -> Rational
findR p q
  | p >= q = error "p must be less than q"
  | otherwise = go 1
  where
    -- p と q を分数の形に分解して、整数計算だけで扱えるようにする。
    pNum = numerator p
    pDen = denominator p
    qNum = numerator q
    qDen = denominator q

    -- 分母を 1 から順に増やしながら、条件を満たす分子の範囲を調べる。
    -- その範囲が空でなければ、最初に見つかった分数が最小分母の答えである。
    -- lower は p より大きい最小の整数分子、upper は q より小さい最大の整数分子である。
    -- つまり、p < m / n < q を満たす整数 m が存在するかは lower <= upper で判定できる。
    go n =
      let lower = (pNum * n) `div` pDen + 1
          upper = (qNum * n - 1) `div` qDen
      in if lower <= upper
            then lower % n
            else go (n + 1)

{-
DESCRIPTION:

任意の2つの有理数 p, q について、p < q であるとき、
p < r < q を満たす有理数 r は無数に存在します。

あなたの課題は、分母が最小になるような r の値を求めることです。

例:

p = 1/3, q = 2/3 なら r = 1/2
p = 4/5, q = 9/10 なら r = 5/6

findR という名前の関数を作成し、2つの有理数パラメータ p, q を受け取り、
p < r < q を満たすうちで分母が最小の有理数 r を返すようにします。

findR :: Rational -> Rational -> Rational
findR p q = -- your code

テストでは、p, q は非負であり、p は常に q より小さいものとします。

0 <= p < q
p と q の分母は 100 000 を超えません。
-}