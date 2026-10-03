-- https://www.codewars.com/kata/559b8e46fa060b2c6a0000bf
-- Easy Diagonal

module Codewars.Kata.Choose1 (diagonal) where

diagonal :: Integer -> Integer -> Integer
diagonal n p = choose (n + 1) (p + 1)
  where
    choose total select = go 1 1
      where
        k = min select (total - select)

        go i result
          | i > k     = result
          | otherwise =
              go (i + 1) (result * (total - i + 1) `div` i)

{-
以下の図では、パスカルの三角形の一部があり、線はゼロ（上）から番号付けされています。
淡い青色の左対角線で1と等しい数字だけが対角線0、暗緑色（1, 2, 3, 4, 5, 6, 7）では対角線1、
淡い緑色（1, 3, 6, 10, 15, 21）で対角線2、以下同様に。

代替テキスト

与えられた対角線上の二項係数の合計を計算したいです。
対角線0の合計は8です（S(7, 0と書きます）。
7は開始する線の番号、0は対角線の番号です）。
同様に、S(7,1) は 28 で、S(7,2) は 56 です。

開始する直線を n で、対角線の数を p とする S(n, p) を計算するプログラムを書いていただけますか？

関数は n と p（常に n ≥ p ≥ 0）をパラメータとして受け取り、合計を返します。

例：

diagonal(20, 3) => 5985
diagonal(20, 4) => 20349
ヒント：

対角線を上から下へたどり、右側の対角線上の数字をご確認ください。


-}
